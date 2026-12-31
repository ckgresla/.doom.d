"""Measure an installed debug instance on a named disposable emulator. No personal notes."""

import argparse
import csv
import hashlib
import json
import os
import platform
import statistics
import subprocess
import time
from datetime import UTC, datetime
from pathlib import Path

p = argparse.ArgumentParser()
p.add_argument("--serial", required=True)
p.add_argument("--out", type=Path, required=True)
p.add_argument("--runs", type=int, default=5)
p.add_argument("--apk", type=Path, required=True)
args = p.parse_args()
if not args.serial.startswith("emulator-") or args.runs < 1:
    raise SystemExit("Select a disposable emulator and at least one pair")
pkg = "dev.ckg.orgphone"


def adb(*parts):
    return subprocess.check_output(
        ["adb", "-s", args.serial, *parts], text=True, timeout=60
    ).strip()


def shell(command):
    return adb("shell", command)


def private(command):
    return shell(f"run-as {pkg} sh -c 'cd files; {command}'")


if shell("getprop ro.kernel.qemu") != "1":
    raise SystemExit("Refusing to reset editor state outside an emulator")


def launch():
    shell(f"am start -n {pkg}/.Launch")


def stop():
    shell(f"am force-stop {pkg}")


def frames():
    raw = shell("dumpsys gfxinfo " + pkg + " framestats")
    cols = []
    samples = []
    for row in csv.reader(raw.splitlines()):
        if not row:
            continue
        if row[0] == "Flags":
            cols = row
        elif cols and row[0] == "0" and len(row) == len(cols):
            f = dict(zip(cols, row))
            dur = (int(f["FrameCompleted"]) - int(f["IntendedVsync"])) / 1e6
            if 0 < dur < 5000:
                samples.append(dur)
    return samples


def trial(profile):
    stop()
    private(
        f"echo {profile} >profile; : >measure; : >failure; : >started; : >results.json; : >editor-state"
    )
    start = time.monotonic()
    launch()
    ready = None
    while time.monotonic() - start < 45:
        failure = private("cat failure")
        if failure:
            raise RuntimeError(failure)
        if ready is None and private("cat started"):
            ready = 1000 * (time.monotonic() - start)
        data = private("cat results.json")
        if data:
            break
        time.sleep(0.18)
    else:
        raise TimeoutError("No completed benchmark")
    r = json.loads(data)
    if r["profile"] != profile or not r["checks"] or not all(r["checks"].values()):
        raise RuntimeError(r["checks"])
    if ready is None:
        ready = 1000 * (time.monotonic() - start)
    r["samples"]["launch_to_ready_upper_ms"] = [ready]
    r["samples"]["profile_start_ms"] = [float(private("cat started").split()[3])]
    time.sleep(0.65)
    shell("dumpsys gfxinfo " + pkg + " reset")
    shell(
        "input swipe 470 1520 470 660 650; sleep .25; input swipe 470 660 470 1520 650; sleep .25"
    )
    fs = frames()
    if not fs:
        raise RuntimeError("No Android frame data")
    r["samples"]["app_frame_ms"] = fs
    r["samples"]["app_frame_p95_ms"] = [
        statistics.quantiles(fs, n=100, method="inclusive")[94]
    ]
    return r


out = args.out
out.mkdir(exist_ok=True, parents=True)
digest = hashlib.sha256(args.apk.read_bytes()).hexdigest()
report = {
    "time": datetime.now(UTC).isoformat(),
    "host": platform.machine(),
    "cores": os.cpu_count(),
    "load": os.getloadavg(),
    "android": shell("getprop ro.build.version.sdk"),
    "abi": shell("getprop ro.product.cpu.abi"),
    "device": shell("getprop ro.product.model"),
    "apk": digest,
    "runs": [],
    "errors": [],
}


def record():
    (out / "runs.json").write_text(json.dumps(report, indent=2) + "\n")


def audit_ui():
    stop()
    private("echo mobile >profile; if test -f measure; then mv measure measure.off; fi; "
            ": >audit-ui; : >audit.json; : >motion.json; : >failure")
    launch()
    for _ in range(90):
        time.sleep(0.4)
        failure = private("cat failure")
        if failure:
            raise RuntimeError(failure)
        data = private("cat audit.json")
        if data:
            break
    else:
        raise TimeoutError("No UI audit from debug APK")
    audit = json.loads(data)
    report["ui"] = audit
    record()
    if audit["light"] or audit["dark"] or audit["errors"]:
        raise RuntimeError(audit)
    time.sleep(0.6)
    for name, interrupt in [("coast", ""), ("brake", "; sleep .10; input tap 520 750")]:
        private(": >motion.json")
        shell("input swipe 530 1690 530 617 230" + interrupt)
        time.sleep(1.1)
        motion = private("cat motion.json")
        if not motion:
            raise AssertionError(f"No recorded fling for {name}")
        start, speed, end, offset = audit[name] = json.loads(motion)
        record()
        if end <= start or offset or speed <= 0:
            raise AssertionError(f"Bad scroll for {name}: {motion}")
    if audit["brake"][2] - audit["brake"][0] >= audit["coast"][2] - audit["coast"][0]:
        raise AssertionError("New touch did not shorten the glide")
    print(f'UI audit passed in {len(audit["modes"])} modes, {audit["faces"]} loaded faces')


installed = False
try:
    adb("install", "--no-incremental", "-r", str(args.apk))
    installed = True
    launch()
    time.sleep(4)
    for i in range(args.runs):
        for profile in ["minimal", "mobile"]:
            r = trial(profile)
            if (
                report["runs"]
                and r["fixture_sha256"] != report["runs"][0]["fixture_sha256"]
            ):
                raise ValueError("Fixture changed")
            report["runs"].append(r)
            record()
            print(
                profile,
                i + 1,
                r["samples"]["consult_first_ms"],
                len(r["samples"]["app_frame_ms"]),
                flush=True,
            )
    audit_ui()
except BaseException as e:
    report["errors"].append(type(e).__name__)
    record()
    raise
finally:
    if installed:
        stop()
        private(
            "echo mobile >profile; if test -f measure; then mv measure measure.off; fi; if test -f audit-ui; then mv audit-ui audit-ui.off; fi; : >editor-state"
        )
        launch()
rows = [
    "# ARM64 Android emulator results",
    "",
    f"{args.runs} alternating pairs. Same GNU Emacs runtime and synthetic 6,000-heading buffer. Zero failed runs.",
    "",
    "| Milliseconds | Minimal median [range] | Mobile median [range] |",
    "|---|---:|---:|",
]
for name in report["runs"][0]["samples"]:
    values = []
    for profile in ("minimal", "mobile"):
        med = [
            statistics.median(x["samples"][name])
            for x in report["runs"]
            if x["profile"] == profile
        ]
        values.append(f"{statistics.median(med):.3f} [{min(med):.3f}, {max(med):.3f}]")
    rows.append("| " + name + " | " + " | ".join(values) + " |")
rows.extend(
    [
        "",
        "Each entry summarizes run medians. The launch upper bound includes ADB polling. App frames are Android renderer times during two synthetic swipes, not touch-to-photon latency. The first heading collection builds the candidate list. Repeat runs include the mobile cache. Both profiles use the same Consult and Orderless code. Debug-only emulator observations cannot establish release or Galaxy performance.",
        "",
    ]
)
(out / "summary.md").write_text("\n".join(rows))
