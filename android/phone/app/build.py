"""Build a side-by-side, local ARM64 Android application with a pinned GNU runtime."""

import argparse
import hashlib
import os
import subprocess
import tempfile
import zipfile
from pathlib import Path

from fontTools.ttLib import TTCollection

from phone_sources import extracts

src = Path(__file__).resolve().parent
doom = src.parents[2]
p = argparse.ArgumentParser()
p.add_argument("--runtime", type=Path, required=True)
p.add_argument("--out", type=Path, required=True)
p.add_argument("--debug", action="store_true")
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
        "CN=Org Phone Local",
    )
    key.chmod(0o600)
with tempfile.TemporaryDirectory() as td:
    t = Path(td)
    manifest = (src / "AndroidManifest.xml").read_text()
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
        for item in base.infolist():
            if item.filename == "AndroidManifest.xml" or item.filename.startswith(
                "META-INF/"
            ):
                continue
            apk.writestr(item, base.read(item), compresslevel=1)
        apk.write(t / "classes.dex", "classes2.dex")
        for lib in jars:
            with zipfile.ZipFile(lib) as z:
                for name in z.namelist():
                    if name.endswith(".properties") and not name.startswith(
                        "META-INF/"
                    ):
                        apk.writestr(name, z.read(name))

        def asset(path, name):
            apk.write(path, "assets/profile/" + str(name))

        for name in ["evil", "goto-chg", "compat", "vertico", "orderless", "consult"]:
            paths = list((args.packages / name).glob("*.el"))
            if not paths:
                raise ValueError("Missing " + name)
            for path in paths:
                if not path.name.endswith(("-autoloads.el", "-pkg.el")):
                    asset(path, "phone/packages/" + path.name)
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

        for name, data in extracts(doom).items():
            apk.writestr("assets/profile/phone/" + name, data)
        for path in src.glob("*.el"):
            if path.name != "bench.el" or args.debug:
                asset(path, "phone/" + path.name)
        asset(src / "info.org", "notes/info.org")
        if args.debug:
            asset(src.parent / "scroll-study.el", "phone/scroll-study.el")
        apk.writestr("assets/profile/.emacs", '(load "~/phone/start.el" nil t)\n')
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
