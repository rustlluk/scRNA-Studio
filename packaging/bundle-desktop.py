"""Install the pinned Electron distribution and Studio window beside the R payload."""
import argparse
import hashlib
import json
import platform
import shutil
import subprocess
import sys
import tempfile
import zipfile
from pathlib import Path

# From the checksums.json in the locked electron npm package.
CHECKSUMS = {
    "linux-x64": "d481723fa62485b11f9fb475f8d22b4d5646f39a500d4b4767f105c98140ed97",
    "win32-x64": "79952d052efe63056a11e868b1261585222a2bad42591d92ee90e7c0e10d1178",
    "darwin-arm64": "953b6663354bfe9cc51a2a75eb272d1f661a5c508bb0dab0f00cc94325d595ac",
    "darwin-x64": "437f2d5572d70ba33109620f246045075849a2042bc2f3c487cf04adb1f5752f",
}
SOURCE = Path(__file__).resolve().parents[1] / "desktop"


def install(payload, archive):
    version = json.loads((SOURCE / "package.json").read_text())["devDependencies"]["electron"]
    arch = "arm64" if platform.machine().lower() in ("arm64", "aarch64") else "x64"
    target = f"{sys.platform}-{arch}"
    digest = CHECKSUMS[target]
    dest = payload / "electron"
    dest.mkdir()
    with tempfile.TemporaryDirectory() as work:
        if not archive:
            archive = Path(work) / "electron.zip"
            url = f"https://github.com/electron/electron/releases/download/v{version}/electron-v{version}-{target}.zip"
            subprocess.run(["curl", "-fsSL", "--retry", "3", url, "-o", str(archive)], check=True)
        checksum = hashlib.sha256()
        with archive.open("rb") as source:
            for chunk in iter(lambda: source.read(1024 * 1024), b""):
                checksum.update(chunk)
        if checksum.hexdigest() != digest:
            raise SystemExit(f"Unexpected Electron {version} checksum for {target}")
        if sys.platform == "darwin":
            subprocess.run(["ditto", "-x", "-k", archive, dest], check=True)
        elif sys.platform == "win32":
            with zipfile.ZipFile(archive) as dist:
                dist.extractall(dest)
        else:
            subprocess.run(["unzip", "-q", archive, "-d", dest], check=True)
    app = payload / "app" / "desktop"
    app.mkdir()
    for name in ("package.json", "main.cjs", "preload.cjs", "runtime.cjs", "start.html"):
        shutil.copyfile(SOURCE / name, app / name)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("payload", type=Path)
    parser.add_argument("--archive", type=Path, help="Use a cached Electron archive, still verified")
    args = parser.parse_args()
    install(args.payload, args.archive)
