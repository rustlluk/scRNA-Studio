"""Make CRAN's R runtime and the restored R packages movable with the app."""

import os
from pathlib import Path
import shutil
import subprocess
import sys


FRAMEWORK = "/Library/Frameworks/R.framework"


def relocate_config(runtime):
    # Rscript uses RHOME, but bin/R normally overwrites R_HOME with CRAN's prefix.
    for name in ("bin/R", "etc/ldpaths"):
        path = runtime / name
        path.write_text(path.read_text().replace(f"{FRAMEWORK}/Resources", "${R_HOME}"))
    environ = runtime / "etc/Renviron"
    environ.write_text(environ.read_text().replace(
        "R_QPDF=${R_QPDF-'/Library/Frameworks/R.framework/Resources/bin/qpdf'}",
        'R_QPDF="${R_HOME}/bin/qpdf"'))
    makeconf = runtime / "etc/Makeconf"
    makeconf.write_text(makeconf.read_text().replace(
        f"-F{FRAMEWORK}/.. -framework R", "$(LIBR0) -lR"))

    fonts = runtime / "fontconfig/fonts"
    for link in (fonts / "conf.d").iterdir():
        if link.is_symlink():
            target = runtime / "fontconfig/fontconfig/conf.avail" / link.name
            target = target.resolve(strict=True)
            link.unlink()
            link.symlink_to(os.path.relpath(target, link.parent))
    # Leave only the per-user cache directories in fonts.conf.
    config = fonts / "fonts.conf"
    config.write_text(config.read_text().replace(
        f"<cachedir>{FRAMEWORK}/Resources/fontconfig/cache</cachedir>", ""))


def library_names(output):
    # otool repeats the filename header and load commands for each architecture.
    # install_name_tool applies one set of edits to the whole universal binary.
    return dict.fromkeys(
        line.strip().split(" (compatibility version", 1)[0]
        for line in output.splitlines() if line.strip() and not line.endswith(":")
    )


def relocate_libraries(root):
    pending = []
    for path in root.rglob("*"):
        if path.is_symlink() or not path.is_file():
            continue
        if path.suffix in (".so", ".dylib") or os.access(path, os.X_OK):
            kind = subprocess.check_output(["file", "-b", path], text=True)
            if "Mach-O" in kind and "dSYM" not in kind:
                pending.append(path)

    while pending:
        binary = pending.pop()
        names = library_names(subprocess.check_output(["otool", "-L", binary], text=True))
        ids = library_names(subprocess.check_output(["otool", "-D", binary], text=True))
        changes = []
        if any(name.startswith("/") for name in ids):
            changes.extend(["-id", f"@loader_path/{binary.name}"])
        for name in names:
            if name in ids:
                continue
            if name.startswith(f"{FRAMEWORK}/"):
                # CRAN uses different version directories on Intel and arm64.
                target = root / "runtime/lib" / Path(name).name
                if not target.is_file():
                    raise FileNotFoundError(f"{binary} needs {name}, missing {target}")
            elif name.startswith(("/opt/R/", "/opt/homebrew/", "/usr/local/")):
                target = root / "external" / name.lstrip("/")
                if not target.exists():
                    target.parent.mkdir(parents=True, exist_ok=True)
                    shutil.copy(name, target)
                    pending.append(target)  # Include transitive dependencies.
            else:
                continue
            relative = os.path.relpath(target, binary.parent)
            changes.extend(["-change", name, f"@loader_path/{relative}"])

        binary.chmod(binary.stat().st_mode | 0o200)
        if changes:
            subprocess.run(["install_name_tool", *changes, binary], check=True)
        subprocess.run(["codesign", "--force", "--sign", "-", binary], check=True)


if __name__ == "__main__":
    payload = Path(sys.argv[1]).resolve()
    relocate_config(payload / "runtime")
    relocate_libraries(payload)
