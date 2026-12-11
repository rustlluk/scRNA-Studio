#!/usr/bin/env python3
"""Generate all platform icons for scRNA Studio from assets/icon/scrna-studio.svg."""

from pathlib import Path
import shutil
import struct
import subprocess
import tempfile
from PIL import Image

ROOT = Path(__file__).resolve().parent.parent
MASTER_SVG = ROOT / "assets" / "icon" / "scrna-studio.svg"


def render_png(svg_path: Path, out_png: Path, size: int) -> None:
    out_png.parent.mkdir(parents=True, exist_ok=True)
    if shutil.which("inkscape"):
        subprocess.run(
            [
                "inkscape",
                str(svg_path),
                "--export-type=png",
                f"--export-filename={out_png}",
                f"--export-width={size}",
                f"--export-height={size}",
            ],
            check=True,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
    elif shutil.which("rsvg-convert"):
        subprocess.run(
            ["rsvg-convert", "-w", str(size), "-h", str(size), "-o", str(out_png), str(svg_path)],
            check=True,
        )
    else:
        subprocess.run(
            ["convert", "-background", "none", "-resize", f"{size}x{size}", str(svg_path), str(out_png)],
            check=True,
        )


def build_icns(png_by_size: dict[int, Path], out_icns: Path) -> None:
    """Pack PNG-encoded Apple ICNS container (macOS 10.7+ standard)."""
    # Standard ICNS chunk types carrying embedded PNG data
    type_map = [
        (16, b"icp4"),
        (32, b"icp5"),
        (64, b"icp6"),
        (128, b"ic07"),
        (256, b"ic08"),
        (512, b"ic09"),
        (1024, b"ic10"),
    ]
    chunks = bytearray()
    for sz, ostype in type_map:
        png_bytes = png_by_size[sz].read_bytes()
        chunks.extend(ostype)
        chunks.extend(struct.pack(">I", len(png_bytes) + 8))
        chunks.extend(png_bytes)
    out_icns.parent.mkdir(parents=True, exist_ok=True)
    header = b"icns" + struct.pack(">I", len(chunks) + 8)
    out_icns.write_bytes(header + bytes(chunks))


def build_ico(png_256: Path, out_ico: Path) -> None:
    out_ico.parent.mkdir(parents=True, exist_ok=True)
    img = Image.open(png_256).convert("RGBA")
    sizes = [(16, 16), (24, 24), (32, 32), (48, 48), (64, 64), (128, 128), (256, 256)]
    img.save(out_ico, format="ICO", sizes=sizes)


def main() -> None:
    if not MASTER_SVG.exists():
        raise SystemExit(f"Missing master SVG: {MASTER_SVG}")

    # Copy SVG to web and Linux packaging destinations
    shutil.copyfile(MASTER_SVG, ROOT / "www" / "favicon.svg")
    shutil.copyfile(MASTER_SVG, ROOT / "packaging" / "linux" / "scrna-studio.svg")

    with tempfile.TemporaryDirectory() as tmp:
        tmp_dir = Path(tmp)
        sizes = [16, 32, 64, 128, 180, 256, 512, 1024]
        pngs = {}
        for sz in sizes:
            out = tmp_dir / f"icon-{sz}.png"
            render_png(MASTER_SVG, out, sz)
            pngs[sz] = out

        # Web favicons
        shutil.copyfile(pngs[32], ROOT / "www" / "favicon-32.png")
        shutil.copyfile(pngs[180], ROOT / "www" / "apple-touch-icon.png")

        # Linux hicolor PNGs
        shutil.copyfile(pngs[256], ROOT / "packaging" / "linux" / "scrna-studio-256.png")
        shutil.copyfile(pngs[512], ROOT / "packaging" / "linux" / "scrna-studio-512.png")

        # Windows .ico
        build_ico(pngs[256], ROOT / "packaging" / "windows" / "scrna-studio.ico")

        # macOS .icns
        build_icns(pngs, ROOT / "packaging" / "macos" / "scrna-studio.icns")

        # Preview PNG in assets/icon for quick visual checks & README/website reuse
        shutil.copyfile(pngs[512], ROOT / "assets" / "icon" / "scrna-studio-512.png")

    print("Generated all scRNA Studio icon assets successfully.")


if __name__ == "__main__":
    main()
