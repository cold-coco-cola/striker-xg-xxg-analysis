#!/usr/bin/env python3
"""Fetch CC-licensed Wikimedia Commons portraits for the 8 core stars via direct
upload.wikimedia.org MD5 paths and render crisp anti-aliased circular PNG avatars
into assets/avatars/.
"""
from __future__ import annotations

import hashlib
import io
import time
import urllib.parse
import urllib.request
from pathlib import Path
from PIL import Image, ImageDraw, ImageOps

USER_AGENT = "StrikerEvaluationProject/1.0 (https://github.com/; educational football analytics)"

# (key, player_en, cn_name, ring_hex, candidate_commons_filenames, top_bias, zoom, x_bias)
STARS = [
    ("cristiano_ronaldo", "Cristiano Ronaldo", "C罗", "#7C3AED",
     ["Ronaldo_in_2018_(cropped).jpg", "Cristiano_Ronaldo_(cropped).jpg"],
     0.04, 1.48, 0.46),
    ("lionel_messi", "Lionel Messi", "梅西", "#2B6CB0",
     ["Lionel-Messi-Argentina-2022-FIFA-World-Cup_(cropped).jpg"],
     0.03, 1.55, 0.56),
    ("erling_haaland", "Erling Haaland", "哈兰德", "#0F766E",
     ["Erling_Haaland_2023_(cropped).jpg", "Erling_Haaland_2023.jpg"],
     0.15, 1.05, 0.50),
    ("robert_lewandowski", "Robert Lewandowski", "莱万", "#7C3AED",
     ["Robert_Lewandowski_2018_(cropped).jpg", "Robert_Lewandowski_2018.jpg"],
     0.15, 1.05, 0.50),
    ("luis_suarez", "Luis Suárez", "苏亚雷斯", "#334155",
     ["Luis_Suárez_2018.jpg", "Luis_Suárez_cropped.jpg"],
     0.12, 1.20, 0.50),
    ("harry_kane", "Harry Kane", "凯恩", "#334155",
     ["Harry_Kane_2023.jpg", "Harry_Kane_2018.jpg", "Harry_Kane_in_Russia_2.jpg"],
     0.12, 1.15, 0.50),
    ("neymar", "Neymar", "内马尔", "#334155",
     ["Neymar_Jr_Presentation_(cropped).jpg", "Neymar_(cropped).jpg", "Neymar_2018_(cropped).jpg"],
     0.03, 2.55, 0.76),
    ("karim_benzema", "Karim Benzema", "本泽马", "#334155",
     ["Karim_Benzema_wearing_Real_Madrid_home_kit_2021-2022_(cropped).jpg", "Karim_Benzema_2022_(cropped).jpg"],
     0.10, 1.15, 0.50),
]

OUT_DIR = Path("assets/avatars")
RAW_DIR = Path("assets/avatars/.raw")
OUT_SIZE = 320


def commons_url(filename: str) -> str:
    fname = filename.replace(" ", "_")
    md5 = hashlib.md5(fname.encode("utf-8")).hexdigest()
    return f"https://upload.wikimedia.org/wikipedia/commons/{md5[0]}/{md5[:2]}/{urllib.parse.quote(fname)}"


def commons_page_url(filename: str) -> str:
    return f"https://commons.wikimedia.org/wiki/File:{urllib.parse.quote(filename.replace(' ', '_'))}"


def http_get_bytes(url: str, retries: int = 3) -> bytes:
    last_err = None
    for attempt in range(retries):
        try:
            req = urllib.request.Request(url, headers={"User-Agent": USER_AGENT})
            with urllib.request.urlopen(req, timeout=25) as resp:
                return resp.read()
        except Exception as exc:
            last_err = exc
            if "404" in str(exc):
                raise
            time.sleep(2.0 * (attempt + 1))
    raise RuntimeError(f"Failed GET {url}: {last_err}")


def hex_to_rgba(h: str, alpha: int = 255) -> tuple[int, int, int, int]:
    h = h.lstrip("#")
    return (int(h[0:2], 16), int(h[2:4], 16), int(h[4:6], 16), alpha)


def make_circular_avatar(
    img_bytes: bytes,
    ring_hex: str,
    top_bias: float = 0.14,
    zoom: float = 1.05,
    x_bias: float = 0.50,
    out_size: int = OUT_SIZE,
) -> Image.Image:
    im = Image.open(io.BytesIO(img_bytes))
    im = ImageOps.exif_transpose(im).convert("RGBA")
    w, h = im.size
    side = int(min(w, h) / zoom)
    left = max(0, min(w - side, int((w - side) * x_bias)))
    top = max(0, min(h - side, int((h - side) * top_bias)))
    crop = im.crop((left, top, left + side, top + side))

    ss = out_size * 4
    ring_px = int(ss * 0.055)
    white_px = int(ss * 0.025)
    pad = ring_px + white_px
    inner = ss - 2 * pad

    crop_hi = crop.resize((inner, inner), Image.Resampling.LANCZOS)
    canvas = Image.new("RGBA", (ss, ss), (0, 0, 0, 0))
    draw = ImageDraw.Draw(canvas)
    draw.ellipse((0, 0, ss - 1, ss - 1), fill=hex_to_rgba(ring_hex, 255))
    draw.ellipse((ring_px, ring_px, ss - 1 - ring_px, ss - 1 - ring_px), fill=(255, 255, 255, 255))

    mask = Image.new("L", (inner, inner), 0)
    ImageDraw.Draw(mask).ellipse((0, 0, inner - 1, inner - 1), fill=255)
    canvas.paste(crop_hi, (pad, pad), mask)
    return canvas.resize((out_size, out_size), Image.Resampling.LANCZOS)


def main() -> None:
    OUT_DIR.mkdir(parents=True, exist_ok=True)
    RAW_DIR.mkdir(parents=True, exist_ok=True)

    records = []
    for key, player_en, cn_name, ring_hex, candidates, top_bias, zoom, x_bias in STARS:
        raw_path = RAW_DIR / f"{key}.img"
        meta_path = RAW_DIR / f"{key}.txt"
        chosen = None
        img_bytes = None

        if raw_path.exists() and meta_path.exists() and raw_path.stat().st_size > 2000:
            cached_name = meta_path.read_text(encoding="utf-8").strip()
            if cached_name == candidates[0]:
                chosen = cached_name
                img_bytes = raw_path.read_bytes()
                print(f"[avatar] Cached {player_en}: {chosen} ({len(img_bytes)} B)")

        if chosen is None:
            for cand in candidates:
                url = commons_url(cand)
                try:
                    print(f"[avatar] Downloading {player_en}: {cand} ...")
                    img_bytes = http_get_bytes(url)
                    chosen = cand
                    raw_path.write_bytes(img_bytes)
                    meta_path.write_text(chosen, encoding="utf-8")
                    time.sleep(1.2)
                    break
                except Exception as exc:
                    print(f"    candidate failed ({cand}): {exc}")
            if not chosen or img_bytes is None:
                raise RuntimeError(f"All candidates failed for {player_en}")

        out_path = OUT_DIR / f"{key}.png"
        avatar = make_circular_avatar(img_bytes, ring_hex=ring_hex, top_bias=top_bias, zoom=zoom, x_bias=x_bias)
        avatar.save(out_path, format="PNG")
        print(f"    -> saved {out_path} ({avatar.size[0]}x{avatar.size[1]})")
        records.append((key, player_en, cn_name, chosen))

    lines = [
        "# Player Avatar Attribution (Wikimedia Commons)",
        "",
        "Circular player portraits in `assets/avatars/` are cropped from Wikimedia Commons open-licensed portraits.",
        "See each linked Wikimedia Commons file page for exact photographer credit and Creative Commons license terms.",
        "",
        "| Avatar File | Player | Wikimedia Commons File | Source Page |",
        "| :--- | :--- | :--- | :--- |",
    ]
    for key, player_en, cn_name, chosen in records:
        lines.append(f"| `{key}.png` | {player_en} ({cn_name}) | `File:{chosen}` | {commons_page_url(chosen)} |")
    lines.append("")
    (OUT_DIR / "ATTRIBUTION.md").write_text("\n".join(lines), encoding="utf-8")
    print("[avatar] Done! Wrote assets/avatars/ATTRIBUTION.md")


if __name__ == "__main__":
    main()
