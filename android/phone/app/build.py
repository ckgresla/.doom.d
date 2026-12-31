"""Build a side-by-side, local ARM64 Android application with a pinned GNU runtime."""

import argparse
import hashlib
import os
import struct
import subprocess
import tempfile
import zipfile
from pathlib import Path

from fontTools.ttLib import TTCollection

from phone_sources import bundle

src = Path(__file__).resolve().parent
doom = src.parents[2]
p = argparse.ArgumentParser()
p.add_argument("--runtime", type=Path, required=True)
p.add_argument("--out", type=Path, required=True)
p.add_argument("--setup", action="store_true", help="Temporary USB-only import provider")
p.add_argument("--debug", action="store_true")
p.add_argument(
    "--icon", type=Path, help="Custom Mac .icns override (defaults to the Finder icon)"
)
p.add_argument(
    "--packages", type=Path, default=Path.home() / ".emacs.d/.local/straight/build-30.2"
)
p.add_argument("--fonts", type=Path, default=Path.home() / "Library/Fonts")
p.add_argument("--deps", type=Path, default=Path("work/deps"))
args = p.parse_args()
jars = []
for line in (src / "deps.txt").read_text().splitlines():
    digest, dep = line.split()
    local = args.deps / Path(dep).name
    if hashlib.sha256(local.read_bytes()).hexdigest() != digest:
        raise ValueError(dep)
    jars.append(local)
if (
    hashlib.sha256(args.runtime.read_bytes()).hexdigest()
    != "0d44703d92cc5023ed8e9530d8f29ee3a04e5d2d2cc5d7610036446b29e86a2a"
):
    raise SystemExit("Expected the tested GNU Emacs 31.1 ARM64 runtime")
host_jars = []
for line in (src / "tools/host-deps.txt").read_text().splitlines():
    digest, dep = line.split()
    local = args.deps.parent / "host-deps" / Path(dep).name
    if hashlib.sha256(local.read_bytes()).hexdigest() != digest:
        raise ValueError(dep)
    host_jars.append(local)
sdk = Path(os.environ["ANDROID_HOME"])
bt = sdk / "build-tools/35.0.0"
jar = sdk / "platforms/android-35/android.jar"


def run(*args):
    subprocess.run([str(x) for x in args], check=True)


out = args.out.resolve()
out.parent.mkdir(parents=True, exist_ok=True)
key = out.parent / ("local-test.p12" if args.debug else "orgphone-local.p12")
if args.debug:
    os.environ["ORG_PHONE_STORE"] = "android"
else:
    import secrets

    secret = key.with_suffix(".pass")
    if not secret.exists() and not key.exists():
        with os.fdopen(
            os.open(secret, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600), "w"
        ) as f:
            f.write(secrets.token_hex(24))
    os.environ["ORG_PHONE_STORE"] = secret.read_text().strip()

if not key.exists():
    run(
        "keytool",
        "-genkeypair",
        "-keystore",
        key,
        "-storepass:env",
        "ORG_PHONE_STORE",
        "-keypass:env",
        "ORG_PHONE_STORE",
        "-alias",
        "orgphone",
        "-keyalg",
        "RSA",
        "-keysize",
        "3072",
        "-validity",
        "3650",
        "-dname",
        "CN=Phonemacs Local",
    )
    key.chmod(0o600)
with tempfile.TemporaryDirectory() as td:
    t = Path(td)
    icon = args.icon
    if icon is None:
        resource = Path("/Applications/Emacs.app/Icon\r/..namedfork/rsrc").read_bytes()
        start = resource.index(b"icns")
        size = struct.unpack_from(">I", resource, start + 4)[0]
        icon = t / "Emacs.icns"
        icon.write_bytes(resource[start : start + size])
    run("sips", "-s", "format", "png", "-Z", "432", icon, "--out", t / "emacs.png")
    run(bt / "aapt2", "compile", "--dir", src / "tools/res", "-o", t / "icons.zip")
    manifest = (src / "AndroidManifest.xml").read_text()
    if args.setup:
        manifest = manifest.replace("</application>", """
        <provider android:name=".LifeSetup" android:authorities="dev.ckg.orgphone.setup"
          android:exported="true" android:permission="android.permission.DUMP"/>
        </application>""")
    if args.debug:
        manifest = manifest.replace('debuggable="false"', 'debuggable="true"')
    (t / "AndroidManifest.xml").write_text(manifest)
    run(
        bt / "aapt2",
        "link",
        "-I",
        jar,
        "-I",
        args.runtime,
        "--manifest",
        t / "AndroidManifest.xml",
        "-o",
        t / "manifest.apk",
        t / "icons.zip",
    )
    run(
        "javac",
        "--release",
        "11",
        "-classpath",
        os.pathsep.join(map(str, [jar, *jars])),
        "-d",
        t,
        *src.glob("*.java"),
        *([src / "tools/LifeSetup.java"] if args.setup else []),
    )
    run(
        bt / "d8",
        "--lib",
        jar,
        "--min-api",
        "29",
        "--output",
        t,
        *t.rglob("*.class"),
        *jars,
    )
    with (
        zipfile.ZipFile(args.runtime) as base,
        zipfile.ZipFile(
            t / "raw.apk", "w", zipfile.ZIP_DEFLATED, compresslevel=1
        ) as apk,
    ):
        with zipfile.ZipFile(t / "manifest.apk") as manifest:
            apk.writestr("AndroidManifest.xml", manifest.read("AndroidManifest.xml"))
            # Keep the pinned resource IDs used by Emacs's original DEX.
            apk.writestr(
                "res/mipmap-v26/emacs_icon.xml",
                manifest.read("res/mipmap-anydpi-v26/phonemacs.xml"),
            )
            apk.write(t / "emacs.png", "res/drawable/emacs.png")
            apk.write(t / "emacs.png", "res/mipmap/emacs_icon.png")
        for item in base.infolist():
            if item.filename in {
                "res/drawable/emacs.png",
                "res/mipmap/emacs_icon.png",
                "res/mipmap-v26/emacs_icon.xml",
            }:
                continue
            if item.filename == "AndroidManifest.xml" or item.filename.startswith(
                "META-INF/"
            ):
                continue
            if item.filename == "classes.dex":
                (t / "gnu.dex").write_bytes(base.read(item))
                run("java", "-cp", os.pathsep.join(map(str, host_jars)),
                    src / "tools/CommandMode.java", t / "gnu.dex", t / "editor.dex")
                apk.write(t / "editor.dex", "classes.dex")
            else:
                apk.writestr(item, base.read(item), compresslevel=1)
        for dex in t.glob("classes*.dex"):
            index = int(dex.stem[7:] or "1")
            apk.write(dex, f"classes{index + 1}.dex")
        for lib in jars:
            with zipfile.ZipFile(lib) as z:
                for name in z.namelist():
                    if name.endswith(".properties") and not name.startswith(
                        "META-INF/"
                    ):
                        apk.writestr(name, z.read(name))

        def asset(path, name):
            apk.write(path, "assets/profile/" + str(name))

        bundle(apk, doom, args.packages)
        # sfnt-android matches the exact family name. The variable face
        # identifies as "Inter Variable", so export static "Inter" faces.
        collection = TTCollection(args.fonts / "Inter.ttc", lazy=True)
        for style in ("Regular", "Bold"):
            face = next(
                f
                for f in collection.fonts
                if f["name"].getDebugName(1) == "Inter"
                and f["name"].getDebugName(2) == style
            )
            font = t / f"Inter-{style}.ttf"
            face.save(font)
            asset(font, "fonts/" + font.name)
        collection.close()
        for name in [
            "JetBrainsMonoNL-Regular.ttf",
            "JetBrainsMonoNL-Bold.ttf",
        ]:
            asset(args.fonts / name, "fonts/" + name)

        for entry in (src / "tools/fallback.txt").read_text().splitlines():
            digest, name, _url = entry.split()
            local = args.deps.parent / "fallback" / name
            if not local.is_file() or hashlib.sha256(local.read_bytes()).hexdigest() != digest:
                raise SystemExit(f"Missing or unverified fallback asset {name}. See README.md.")
            asset(local, ("fonts/" if name.endswith(".ttf") else "licenses/") + name)

        for path in src.glob("*.el"):
            if path.name != "bench.el" or args.debug:
                asset(path, "phone/" + path.name)
        asset(src / "info.org", "notes/info.org")
        if args.debug:
            asset(src / "tests/ui-audit.el", "phone/ui-audit.el")
            asset(src.parent / "scroll-study.el", "phone/scroll-study.el")
        apk.writestr("assets/profile/.emacs", ";; Phonemacs uses early-init.el.\n")
    run(bt / "zipalign", "-P", "16", "-f", "4", t / "raw.apk", t / "aligned.apk")
    run(
        bt / "apksigner",
        "sign",
        "--ks",
        key,
        "--ks-pass",
        "env:ORG_PHONE_STORE",
        "--out",
        out,
        t / "aligned.apk",
    )
    run(bt / "apksigner", "verify", out)
    print(out)
