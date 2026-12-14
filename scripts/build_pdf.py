"""Build bilingual handbook PDFs with Pandoc, XeLaTeX, and Pillow."""

import argparse
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
from urllib.parse import quote, unquote, urlsplit

from PIL import Image

ROOT = Path(__file__).resolve().parents[1]
DOCS = ROOT / "docs"
TEMPLATES = ROOT / "scripts" / "pdf_templates"
REPO_URL = "https://github.com/cold-coco-cola/striker-xg-xxg-analysis"
SOURCES = {"zh": "STRIKER_EVALUATION_GUIDE.md", "en": "STRIKER_EVALUATION_GUIDE.en.md"}
NAV_RE = re.compile(r"^> \*\*(?:语言 / Language|Language / 语言)\*\*[：:]")
BREAK_RE = re.compile(r"(?<=[_/–-])(?=[\w*])")
TABLE_LAYOUTS = (
    (("Player (clubs", "球员"), (0.23, 0.132, 0.075, 0.105, 0.105, 0.148, 0.085, 0.12), r"\scriptsize"),
    (("Player (2014", "球员"), (0.28, 0.24, 0.24, 0.24), r"\footnotesize"),
    (("Reference group", "参照池"), (0.34, 0.09, 0.285, 0.285), r"\footnotesize"),
    (("Script", "脚本源码"), (0.24, 0.15, 0.34, 0.27), r"\footnotesize"),
)


def find_bin(name: str, fallback: Path) -> str:
    return shutil.which(name) or str(fallback)


def run(args: list[str], cwd: Path, env: dict | None = None) -> str:
    res = subprocess.run(args, cwd=cwd, env=env, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                         encoding="utf-8", errors="replace")
    if res.returncode:
        raise RuntimeError(f"{Path(args[0]).name} failed:\n{res.stdout[-8000:]}")
    return res.stdout


def raw_tex(kind: str, content: str) -> dict:
    return {"t": kind, "c": ["latex", content]}


def walk(node, kind: str):
    if isinstance(node, dict):
        if node.get("t") == kind:
            yield node
        for v in node.values():
            yield from walk(v, kind)
    elif isinstance(node, list):
        for item in node:
            yield from walk(item, kind)


def to_github_url(source: Path, target: str) -> str:
    u = urlsplit(target)
    if u.scheme or u.netloc or not u.path:
        return target
    rel = (source.parent / unquote(u.path)).resolve().relative_to(ROOT).as_posix()
    suffix = u._replace(path="", scheme="", netloc="").geturl()
    return f"{REPO_URL}/blob/main/{quote(rel)}{suffix}"


def wrap_long_tokens(val) -> None:
    if isinstance(val, list):
        for i in reversed(range(len(val))):
            it = val[i]
            if isinstance(it, dict) and it["t"] in ("Code", "Str"):
                txt = it["c"] if it["t"] == "Str" else it["c"][1]
                if len(txt) < 16 or any(ch.isspace() for ch in txt):
                    continue
                parts = BREAK_RE.split(txt)
                if len(parts) > 1:
                    out = []
                    for part in parts:
                        if out:
                            out.append(raw_tex("RawInline", r"\allowbreak{}"))
                        payload = part if it["t"] == "Str" else [it["c"][0], part]
                        out.append({"t": it["t"], "c": payload})
                    val[i:i + 1] = out
            else:
                wrap_long_tokens(it)
    elif isinstance(val, dict):
        wrap_long_tokens(val.get("c"))


def style_table(table: dict) -> list[dict]:
    _, _, cols, (_, header_rows), _, _ = table["c"]
    label = " ".join(n["c"] for n in walk(header_rows[0][1][0] if header_rows else [], "Str"))
    widths, size = (1 / len(cols),) * len(cols), r"\footnotesize"
    for prefixes, fracs, sz in TABLE_LAYOUTS:
        if label.startswith(prefixes) and len(fracs) == len(cols):
            widths, size = fracs, sz
            break
    for col, w in zip(cols, widths):
        col[1] = {"t": "ColWidth", "c": w}
    return [raw_tex("RawBlock", rf"\begin{{guidetable}}{{{size}}}"), table, raw_tex("RawBlock", r"\end{guidetable}")]


def convert_png(source: Path, workdir: Path, target: str, cache: dict[Path, str]) -> str:
    path = (source.parent / unquote(urlsplit(target).path)).resolve()
    if path in cache:
        return cache[path]
    rel = f"figures/figure-{len(cache) + 1:02}.jpg"
    dest = workdir / rel
    dest.parent.mkdir(exist_ok=True)
    with Image.open(path) as im:
        rgba = im.convert("RGBA")
        rgb = Image.new("RGB", rgba.size, "white")
        rgb.paste(rgba, mask=rgba.getchannel("A"))
        rgb.thumbnail((1800, rgb.height), Image.Resampling.LANCZOS)
        rgb.save(dest, quality=85, optimize=True, subsampling="4:2:2")
    cache[path] = rel
    return rel


def build_one(lang: str, pandoc: str, xelatex: str, workdir: Path) -> Path:
    workdir.mkdir(parents=True, exist_ok=True)
    source = DOCS / SOURCES[lang]
    lines = source.read_text(encoding="utf-8-sig").splitlines(keepends=True)
    idx = next((i for i in range(1, len(lines)) if lines[i].strip()), None)
    if idx is not None and NAV_RE.match(lines[idx]):
        del lines[idx]
    (workdir / "guide.md").write_text("".join(lines), encoding="utf-8")
    doc = json.loads(run([pandoc, "--from=markdown-implicit_figures", "--to=json", "guide.md"], workdir))

    title, overview, *body = doc["blocks"]
    doc["meta"]["title"] = {"t": "MetaInlines", "c": title["c"][2]}
    if lang == "en":
        inlines = title["c"][2]
        split = next(i for i, n in enumerate(inlines) if n["t"] == "Str" and n["c"].endswith(":"))
        doc["meta"]["cover-title"] = {"t": "MetaInlines", "c": inlines[:split] + [{"t": "Str", "c": inlines[split]["c"][:-1]}]}
        doc["meta"]["subtitle"] = {"t": "MetaInlines", "c": inlines[split + 2:]}
    else:
        doc["meta"]["cover-title"] = doc["meta"]["title"]

    for link in walk(doc["blocks"], "Link"):
        link["c"][2][0] = to_github_url(source, link["c"][2][0])
    for hdr in walk(body, "Header"):
        hdr["c"][0] -= 1

    blocks = [raw_tex("RawBlock", r"\begin{guideoverview}"), *overview["c"],
              raw_tex("RawBlock", r"\end{guideoverview}" "\n" r"\guidecontents")]
    figures: dict[Path, str] = {}
    i = 0
    while i < len(body):
        blk = body[i]
        i += 1
        t = blk["t"]
        if t == "Table":
            blocks.extend(style_table(blk))
        elif t == "HorizontalRule":
            blocks.append(raw_tex("RawBlock", r"\guiderule"))
        elif t == "Para" and len(blk["c"]) == 1 and blk["c"][0]["t"] == "Image":
            _, cap, (target, _) = blk["c"][0]["c"]
            jpg = convert_png(source, workdir, target, figures)
            legend = None
            if lang == "en" and i < len(body) and body[i]["t"] == "Para" and len(body[i]["c"]) == 1 and body[i]["c"][0]["t"] == "Emph":
                legend = body[i]
                i += 1
            blocks.append(raw_tex("RawBlock", f"\\begin{{figure}}[!htbp]\n\\guideimage{{{jpg}}}"))
            blocks.append({"t": "Plain", "c": [raw_tex("RawInline", r"\caption{"), *cap, raw_tex("RawInline", "}")]})
            if legend:
                blocks.extend([raw_tex("RawBlock", r"\begin{figurelegend}"), legend, raw_tex("RawBlock", r"\end{figurelegend}")])
            blocks.append(raw_tex("RawBlock", r"\end{figure}"))
        else:
            blocks.append(blk)

    wrap_long_tokens(blocks)
    doc["blocks"] = blocks
    (workdir / "guide.json").write_text(json.dumps(doc, ensure_ascii=False), encoding="utf-8")
    shutil.copyfile(TEMPLATES / "guide_common.tex", workdir / "guide_common.tex")
    run([pandoc, "--from=json", "--to=latex", "--standalone",
         f"--template={TEMPLATES / f'guide_{lang}.tex'}", "--output=guide.tex", "guide.json"], workdir)

    cmd = [xelatex, "-interaction=nonstopmode", "-halt-on-error", "-no-shell-escape"]
    run([*cmd, "-no-pdf", "guide.tex"], workdir)
    run([*cmd, "guide.tex"], workdir)

    out_pdf = DOCS / "pdf" / f"striker_evaluation_guide_{lang}.pdf"
    out_pdf.parent.mkdir(exist_ok=True)
    shutil.copyfile(workdir / "guide.pdf", out_pdf)
    print(f"{lang}: {len(figures)} figures -> {out_pdf.relative_to(ROOT).as_posix()} ({out_pdf.stat().st_size / 1_048_576:.2f} MiB)")
    return out_pdf


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--lang", choices=("zh", "en", "all"), default="all")
    args = ap.parse_args()

    pandoc = find_bin("pandoc", Path("D:/anaconda/Scripts/pandoc.exe"))
    local_app = Path(os.environ.get("LOCALAPPDATA", Path.home() / "AppData" / "Local"))
    xelatex = find_bin("xelatex", local_app / "Programs/MiKTeX/miktex/bin/x64/xelatex.exe")

    langs = tuple(SOURCES) if args.lang == "all" else (args.lang,)
    with tempfile.TemporaryDirectory(prefix="striker-pdf-") as tmp:
        for lang in langs:
            build_one(lang, pandoc, xelatex, Path(tmp) / lang)


if __name__ == "__main__":
    main()
