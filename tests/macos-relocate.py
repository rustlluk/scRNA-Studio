"""Exercise the Mach-O edits for a universal R library without requiring Xcode."""

from pathlib import Path
import runpy
import subprocess
import tempfile
from unittest.mock import call, patch


relocate = runpy.run_path(Path(__file__).resolve().parents[1] / "packaging/macos/relocate.py")

with tempfile.TemporaryDirectory() as work:
    root = Path(work)
    libs = root / "runtime/lib"
    libs.mkdir(parents=True)
    binary = libs / "libRblas.vecLib.dylib"
    binary.touch()
    (libs / "libR.dylib").touch()
    prefix = "/Library/Frameworks/R.framework/Resources/lib"
    dependency = f"{prefix}/libR.dylib"

    def output(args, *, text):
        tool, flag, path = args
        if tool == "file":
            return "Mach-O universal binary" if path == binary else "empty"
        assert tool == "otool" and path == binary
        lines = []
        for arch in ("x86_64", "arm64"):
            lines.append(f"{binary} (architecture {arch}):")
            if flag == "-D":
                lines.append(f"{prefix}/{binary.name}")
            else:
                for name in (f"{prefix}/{binary.name}", dependency, "/usr/lib/libSystem.B.dylib"):
                    lines.append(f"\t{name} (compatibility version 1.0.0, current version 1.0.0)")
        return "\n".join(lines)

    with patch.object(subprocess, "check_output", output), patch.object(subprocess, "run") as run:
        relocate["relocate_libraries"](root)
        assert run.call_args_list == [
            call(["install_name_tool", "-id", f"@loader_path/{binary.name}",
                  "-change", dependency, "@loader_path/libR.dylib", binary], check=True),
            call(["codesign", "--force", "--sign", "-", binary], check=True),
        ], run.call_args_list
    print("Passed universal macOS library relocation and signing order.")
