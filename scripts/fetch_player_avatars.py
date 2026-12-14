"""Fetch CC-licensed Wikimedia Commons portraits and crop circular PNG avatars."""

from __future__ import annotations

import hashlib
import io
from pathlib import Path
import time
from urllib.parse import quote

from PIL import Image, ImageDraw, ImageOps
import requests

USER_AGENT = "StrikerEvaluationProject/1.0 (https://github.com/cold-coco-cola/striker-xg-xxg-analysis)"
OUT_DIR = Path(__file__).resolve().parents[1] / "assets" / "avatars"
OUT_SIZE = 320

# (key, player_en, cn_name, ring_hex, commons_filename, top_bias, zoom, x_bias)
STARS = (
    ("cristiano_ronaldo", "Cristiano Ronaldo", "C罗", "#7C3AED", "Ronaldo_in_2018_(cropped).jpg", 0.04, 1.48, 0.46),
    ("lionel_messi", "Lionel Messi", "梅西", "#2B6CB0", "Lionel-Messi-Argentina-2022-FIFA-World-Cup_(cropped).jpg", 0.03, 1.55, 0.56),
    ("erling_haaland", "Erling Haaland", "哈兰德", "#0F766E", "Erling_Haaland_2023_(cropped).jpg", 0.15, 1.05, 0.50),
    ("robert_lewandowski", "Robert Lewandowski", "莱万", "#7C3AED", "Robert_Lewandowski_2018_(cropped).jpg", 0.15, 1.05, 0.50),
    ("luis_suarez", "Luis Suárez", "苏亚雷斯", "#334155", "Luis_Suárez_2018.jpg", 0.12, 1.20, 0.50),
    ("harry_kane", "Harry Kane", "凯恩", "#334155", "Harry_Kane_2023.jpg", 0.12, 1.15, 0.50),
    ("neymar", "Neymar", "内马尔", "#334155", "Neymar_Jr_Presentation_(cropped).jpg", 0.03, 2.55, 0.76),
    ("karim_benzema", "Karim Benzema", "本泽马", "#334155", "Karim_Benzema_wearing_Real_Madrid_home_kit_2021-2022_(cropped).jpg", 0.10, 1.15, 0.50),
)


def commons_url(filename: str) -> str:
    fname = filename.replace(" ", "_")
    md5 = hashlib.md5(fname.encode("utf-8")).hexdigest()
    return f"https://upload.wikimedia.org/wikipedia/commons/{md5[0]}/{md5[:2]}/{quote(fname)}"


def make_avatar(img_bytes: bytes, ring_hex: str, top_bias: float, zoom: float, x_bias: float) -> Image.Image:
    im = ImageOps.exif_transpose(Image.open(io.BytesIO(img_bytes))).convert("RGBA")
    w, h = im.size
    side = int(min(w, h) / zoom)
    left = max(0, min(w - side, int((w - side) * x_bias)))
    top = max(0, min(h - side, int((h - side) * top_bias)))
    crop = im.crop((left, top, left + side, top + side))

    ss = OUT_SIZE * 4
    ring_px, white_px = int(ss * 0.055), int(ss * 0.025)
    pad = ring_px + white_px
    inner = ss - 2 * pad
    hx = ring_hex.lstrip("#")
    ring_rgba = (int(hx[0:2], 16), int(hx[2:4], 16), int(hx[4:6], 16), 255)

    canvas = Image.new("RGBA", (ss, ss), (0, 0, 0, 0))
    draw = ImageDraw.Draw(canvas)
    draw.ellipse((0, 0, ss - 1, ss - 1), fill=ring_rgba)
    draw.ellipse((ring_px, ring_px, ss - 1 - ring_px, ss - 1 - ring_px), fill=(255, 255, 255, 255))

    mask = Image.new("L", (inner, inner), 0)
    ImageDraw.Draw(mask).ellipse((0, 0, inner - 1, inner - 1), fill=255)
    canvas.paste(crop.resize((inner, inner), Image.Resampling.LANCZOS), (pad, pad), mask)
    return canvas.resize((OUT_SIZE, OUT_SIZE), Image.Resampling.LANCZOS)


def main() -> None:
    OUT_DIR.mkdir(parents=True, exist_ok=True)
    sess = requests.Session()
    sess.headers["User-Agent"] = USER_AGENT

    lines = [
        "# Player Avatar Attribution (Wikimedia Commons)", "",
        "Circular player portraits in `assets/avatars/` are cropped from Wikimedia Commons open-licensed portraits.", "",
        "| Avatar File | Player | Wikimedia Commons File | Source Page |",
        "| :--- | :--- | :--- | :--- |",
    ]
    for key, player_en, cn_name, ring_hex, fname, top_bias, zoom, x_bias in STARS:
        resp = sess.get(commons_url(fname), timeout=25)
        resp.raise_for_status()
        make_avatar(resp.content, ring_hex, top_bias, zoom, x_bias).save(OUT_DIR / f"{key}.png", format="PNG")
        page_url = f"https://commons.wikimedia.org/wiki/File:{quote(fname.replace(' ', '_'))}"
        lines.append(f"| `{key}.png` | {player_en} ({cn_name}) | `File:{fname}` | {page_url} |")
        time.sleep(1.0)

    (OUT_DIR / "ATTRIBUTION.md").write_text("\n".join(lines) + "\n", encoding="utf-8")


if __name__ == "__main__":
    main()
