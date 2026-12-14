"""Build the striker evaluation guides with Pandoc, XeLaTeX, and Pillow."""

import argparse
from contextlib import contextmanager
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
from urllib.parse import quote, unquote, urlsplit
from uuid import uuid4

from PIL import Image


ROOT = Path(__file__).resolve().parents[1]
DOCS = ROOT / "docs"
TEMPLATES = ROOT / "scripts" / "pdf_templates"
REPOSITORY = "https://github.com/cold-coco-cola/striker-xg-xxg-analysis"
SOURCES = {"zh": "STRIKER_EVALUATION_GUIDE.md", "en": "STRIKER_EVALUATION_GUIDE.en.md"}
NAVIGATION = re.compile(r"^> \*\*(?:语言 / Language|Language / 语言)\*\*[：:]")
FILENAME_BREAK = re.compile(r"(?<=[_/–-])(?=[\w*])")
MAX_PDF_BYTES = 6_000_000
TABLE_LAYOUTS = (
    (("Player (clubs", "球员"),
     (0.23, 0.132, 0.075, 0.105, 0.105, 0.148, 0.085, 0.12), r"\scriptsize"),
    (("Player (2014", "球员"), (0.28, 0.24, 0.24, 0.24), r"\footnotesize"),
    (("Reference group", "参照池"), (0.34, 0.09, 0.285, 0.285), r"\footnotesize"),
    (("Script", "脚本源码"), (0.24, 0.15, 0.34, 0.27), r"\footnotesize"),
)


def executable(name, fallback=None):
    path = shutil.which(name)
    if path:
        return path
    if fallback and fallback.is_file():
        return str(fallback)
    raise RuntimeError(f"{name} was not found. Add it to PATH.")


@contextmanager
def build_directory():
    # Inherit the workspace ACL so child processes can read their inputs on Windows.
    directory = ROOT / f".striker-pdf-{uuid4().hex}"
    directory.mkdir()
    try:
        yield directory
    finally:
        if directory.resolve().parent != ROOT:
            raise RuntimeError(f"Build directory moved outside the project: {directory}")
        shutil.rmtree(directory)


def run(args, directory, env=None):
    result = subprocess.run(
        args, cwd=directory, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT, encoding="utf-8", errors="replace",
    )
    if result.returncode:
        raise RuntimeError(f"{Path(args[0]).name} failed:\n{result.stdout[-12000:]}")
    return result.stdout


def raw_tex(kind, content):
    return {"t": kind, "c": ["latex", content]}


def nodes(value, kind):
    """Yield nodes of the requested Pandoc type in document order."""
    if isinstance(value, dict):
        if value.get("t") == kind:
            yield value
        for child in value.values():
            yield from nodes(child, kind)
    elif isinstance(value, list):
        for child in value:
            yield from nodes(child, kind)


def repo_url(source, target):
    url = urlsplit(target)
    if url.scheme or url.netloc or not url.path:
        return target
    path = (source.parent / unquote(url.path)).resolve()
    if not path.is_relative_to(ROOT):
        raise ValueError(f"Repository link points outside the project: {target}")
    suffix = url._replace(path="", scheme="", netloc="").geturl()
    return f"{REPOSITORY}/blob/main/{quote(path.relative_to(ROOT).as_posix())}{suffix}"


def read_guide(pandoc, source, directory):
    lines = source.read_text(encoding="utf-8-sig").splitlines(keepends=True)
    # The navigation is the first nonempty line after the Markdown title.
    first_body_line = next((i for i in range(1, len(lines)) if lines[i].strip()), None)
    if first_body_line is not None and NAVIGATION.match(lines[first_body_line]):
        del lines[first_body_line]
    markdown = directory / "guide.md"
    markdown.write_text("".join(lines), encoding="utf-8")
    return json.loads(run([
        pandoc, "--from=markdown-implicit_figures", "--to=json", markdown.name,
    ], directory))


def wrap_identifiers(value):
    """Add invisible breakpoints to filenames and code identifiers."""
    if isinstance(value, list):
        for position in reversed(range(len(value))):
            item = value[position]
            if isinstance(item, dict) and item["t"] in ("Code", "Str"):
                contents = item["c"] if item["t"] == "Str" else item["c"][1]
                if len(contents) < 16 or any(char.isspace() for char in contents):
                    continue
                parts = FILENAME_BREAK.split(contents)
                if len(parts) > 1:
                    inlines = []
                    for part in parts:
                        if inlines:
                            inlines.append(raw_tex("RawInline", r"\allowbreak{}"))
                        payload = part if item["t"] == "Str" else [item["c"][0], part]
                        inlines.append({"t": item["t"], "c": payload})
                    value[position:position + 1] = inlines
            else:
                wrap_identifiers(item)
    elif isinstance(value, dict):
        wrap_identifiers(value.get("c"))


def table_blocks(table):
    # Pandoc's table AST stores the header rows separately from the column specs.
    _, _, columns, (_, header_rows), _, _ = table["c"]
    first_cell = header_rows[0][1][0] if header_rows else []
    label = " ".join(node["c"] for node in nodes(first_cell, "Str"))
    widths, size = (1 / len(columns),) * len(columns), r"\footnotesize"
    for prefixes, fractions, font_size in TABLE_LAYOUTS:
        if label.startswith(prefixes) and len(fractions) == len(columns):
            widths, size = fractions, font_size
            break
    for column, width in zip(columns, widths):
        column[1] = {"t": "ColWidth", "c": width}
    return [
        raw_tex("RawBlock", r"\begin{guidetable}" + f"{{{size}}}"),
        table,
        raw_tex("RawBlock", r"\end{guidetable}"),
    ]


def convert_figure(source, directory, target, figures):
    path = (source.parent / unquote(urlsplit(target).path)).resolve()
    if path in figures:
        return figures[path]
    if path.suffix.lower() != ".png":
        raise ValueError(f"Expected a PNG figure, got {target}")
    name = f"figures/figure-{len(figures) + 1:02}.jpg"
    destination = directory / name
    destination.parent.mkdir(exist_ok=True)
    with Image.open(path) as original:
        rgba = original.convert("RGBA")
        rgb = Image.new("RGB", rgba.size, "white")
        rgb.paste(rgba, mask=rgba.getchannel("A"))
        rgb.thumbnail((1800, rgb.height), Image.Resampling.LANCZOS)
        rgb.save(destination, quality=85, optimize=True, subsampling="4:2:2")
    figures[path] = name
    return name


def figure_blocks(image, legend, source, directory, figures):
    _, caption, (target, _) = image["c"]
    jpeg = convert_figure(source, directory, target, figures)
    blocks = [
        raw_tex("RawBlock", "\\begin{figure}[!htbp]\n" + rf"\guideimage{{{jpeg}}}"),
        {"t": "Plain", "c": [
            raw_tex("RawInline", r"\caption{"), *caption, raw_tex("RawInline", "}"),
        ]},
    ]
    if legend:
        blocks.extend([
            raw_tex("RawBlock", r"\begin{figurelegend}"),
            legend,
            raw_tex("RawBlock", r"\end{figurelegend}"),
        ])
    blocks.append(raw_tex("RawBlock", r"\end{figure}"))
    return blocks


def prepare_guide(document, lang, source, directory):
    title, overview, *body = document["blocks"]
    if title["t"] != "Header" or overview["t"] != "BlockQuote":
        raise ValueError(f"Expected a title and an overview in {source.name}")
    document["meta"]["title"] = {"t": "MetaInlines", "c": title["c"][2]}
    if lang == "en":
        inlines = title["c"][2]
        split = next(i for i, node in enumerate(inlines)
                     if node["t"] == "Str" and node["c"].endswith(":"))
        heading = inlines[:split] + [{"t": "Str", "c": inlines[split]["c"][:-1]}]
        document["meta"]["cover-title"] = {"t": "MetaInlines", "c": heading}
        document["meta"]["subtitle"] = {"t": "MetaInlines", "c": inlines[split + 2:]}
    else:
        document["meta"]["cover-title"] = document["meta"]["title"]

    for link in nodes(document["blocks"], "Link"):
        link["c"][2][0] = repo_url(source, link["c"][2][0])
    for header in nodes(body, "Header"):
        header["c"][0] -= 1

    blocks = [
        raw_tex("RawBlock", r"\begin{guideoverview}"),
        *overview["c"],
        raw_tex("RawBlock", r"\end{guideoverview}" "\n" r"\guidecontents"),
    ]
    figures = {}
    legend_count = 0
    index = 0
    while index < len(body):
        block = body[index]
        index += 1
        kind = block["t"]
        if kind == "Table":
            blocks.extend(table_blocks(block))
        elif kind == "HorizontalRule":
            blocks.append(raw_tex("RawBlock", r"\guiderule"))
        elif (kind == "Para" and len(block["c"]) == 1
              and block["c"][0]["t"] == "Image"):
            image = block["c"][0]
            legend = None
            if lang == "en" and index < len(body):
                following = body[index]
                if (following["t"] == "Para" and len(following["c"]) == 1
                        and following["c"][0]["t"] == "Emph"):
                    legend = following
                    legend_count += 1
                    index += 1
            blocks.extend(figure_blocks(image, legend, source, directory, figures))
        else:
            blocks.append(block)
    if any(nodes(blocks, "Image")):
        raise ValueError(f"Expected standalone figures in {source.name}")
    wrap_identifiers(blocks)
    document["blocks"] = blocks
    return len(figures), legend_count


def compile_tex(xelatex, directory):
    env = os.environ.copy()
    env.setdefault("SOURCE_DATE_EPOCH", "946684800")
    env["FORCE_SOURCE_DATE"] = "1"
    args = [
        xelatex, "-interaction=nonstopmode", "-halt-on-error", "-file-line-error",
        "-no-shell-escape",
    ]
    previous_state = None
    for pass_number in range(1, 6):
        options = ["-no-pdf"] if pass_number == 1 else []
        run([*args, *options, "guide.tex"], directory, env)
        state = tuple(path.read_bytes() if path.exists() else b""
                      for path in (directory / "guide.aux", directory / "guide.toc",
                                   directory / "guide.out"))
        if state == previous_state:
            break
        previous_state = state
    else:
        raise RuntimeError("XeLaTeX references did not stabilize after five passes.")

    log = (directory / "guide.log").read_text(encoding="utf-8", errors="replace")
    problems = re.findall(
        r"^.*(?:Missing character:|undefined (?:references|citation)|"
        r"Reference .* undefined|Overfull \\[hv]box).*$",
        log, flags=re.MULTILINE | re.IGNORECASE,
    )
    if problems:
        raise RuntimeError("XeLaTeX layout or reference errors:\n" + "\n".join(problems))
    return pass_number


def build_guide(lang, pandoc, xelatex, directory):
    directory.mkdir()
    source = DOCS / SOURCES[lang]
    document = read_guide(pandoc, source, directory)
    figures, legends = prepare_guide(document, lang, source, directory)
    (directory / "guide.json").write_text(json.dumps(document, ensure_ascii=False), encoding="utf-8")
    shutil.copyfile(TEMPLATES / "guide_common.tex", directory / "guide_common.tex")
    run([
        pandoc, "--from=json", "--to=latex", "--standalone",
        f"--template={TEMPLATES / f'guide_{lang}.tex'}", "--output=guide.tex", "guide.json",
    ], directory)
    passes = compile_tex(xelatex, directory)
    pdf = directory / "guide.pdf"
    size = pdf.stat().st_size
    if size > MAX_PDF_BYTES:
        raise RuntimeError(f"{lang} PDF is {size:,} bytes; limit is {MAX_PDF_BYTES:,}.")
    print(f"{lang}: {figures} figures, {legends} figure legends, {passes} XeLaTeX passes, "
          f"{size / 1_000_000:.2f} MB", flush=True)
    return pdf


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--lang", choices=("zh", "en", "all"), default="all")
    args = parser.parse_args()
    try:
        pandoc = executable("pandoc", Path("D:/anaconda/Scripts/pandoc.exe"))
        local_app_data = Path(os.environ.get("LOCALAPPDATA", Path.home() / "AppData" / "Local"))
        xelatex = executable(
            "xelatex", local_app_data / "Programs/MiKTeX/miktex/bin/x64/xelatex.exe",
        )
        languages = SOURCES if args.lang == "all" else (args.lang,)
        with build_directory() as directory:
            results = {
                lang: build_guide(lang, pandoc, xelatex, directory / lang) for lang in languages
            }
            output_dir = DOCS / "pdf"
            output_dir.mkdir(exist_ok=True)
            for lang, pdf in results.items():
                output = output_dir / f"striker_evaluation_guide_{lang}.pdf"
                pdf.replace(output)
                print(output.relative_to(ROOT).as_posix())
    except (OSError, RuntimeError, ValueError) as error:
        parser.exit(1, f"Build failed: {error}\n")


if __name__ == "__main__":
    main()
