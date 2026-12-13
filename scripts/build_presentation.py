"""Build the 18-slide striker-evaluation deck from the project data and figures.

Run: python scripts/build_presentation.py
Dependencies: matplotlib >= 3.8, Pillow, Microsoft YaHei, and R with
data.table, ggplot2 and ggrepel. R renders five figures in a scratch directory.
Set STRIKER_YAHEI_FONT to a YaHei font file if it is outside the system fonts.
"""

from __future__ import annotations

import os
from pathlib import Path
import shutil
import subprocess
from tempfile import TemporaryDirectory
from unittest.mock import patch
from xml.sax.saxutils import escape, quoteattr
from zipfile import ZIP_DEFLATED, ZIP_STORED, ZipFile, ZipInfo

import matplotlib
from PIL import Image, ImageChops, ImageDraw, ImageOps

matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib import font_manager
from matplotlib.mathtext import MathTextParser
from matplotlib.patches import PathPatch
from matplotlib.path import Path as MplPath


ROOT = Path(__file__).resolve().parents[1]
FIGURES = ROOT / "output" / "figures"
AVATARS = ROOT / "assets" / "avatars"
OUTPUT = ROOT / "output" / "striker_evaluation_presentation.pptx"
FONT = "Microsoft YaHei"
W, H = 40 / 3, 7.5
MARGIN = 0.58
CONTENT_W = W - 2 * MARGIN
PAGE_COUNT = 18
FORMULA_DPI = 360

WHITE = "FFFFFF"
INK = "0F172A"
SECONDARY = "64748B"
SLATE = "475569"
BODY = "334155"
RULE = "E2E8F0"
MIST = "F8FAFC"
FOLIO = "94A3B8"
OFF = "1B9E77"
ON = "2B6CB0"
FIN = "D97706"
SPECIAL = "7C3AED"
STAR = "C92A2A"

SLIDE_SCATTERS = ("fig03c", "fig01", "fig04", "fig05", "fig07")
ANALYSIS_FIGURES = (
    "fig08_main10yr_stars_decomp_bar.png",
    "fig09_main10yr_stars_trajectory.png",
    "fig08f_main10yr_dist_net.png",
    "fig08g_main10yr_dist_offball.png",
    "fig08h_main10yr_dist_onball.png",
    "fig08i_main10yr_dist_finishing.png",
)

# STRIKER_EVALUATION_GUIDE.md §1.1. The next table follows the brief's §1.2 values.
PLAYER_TOTALS = (
    ("哈兰德（多特/曼城）", "118.9", "125", "22/25", "0", "103", "0.87"),
    ("莱万（拜仁/巴萨）", "297.7", "280", "39/43", "4", "237", "0.80"),
    ("苏亚雷斯（巴萨/马竞）", "224.8", "179", "14/17", "2", "163", "0.73"),
    ("C罗（皇马/尤文/曼联）", "250.3", "234", "51/63", "6", "177", "0.71"),
    ("梅西（巴萨/巴黎）", "283.8", "253", "28/39", "30", "195", "0.69"),
    ("凯恩（热刺/拜仁）", "323.4", "246", "38/42", "2", "206", "0.64"),
    ("本泽马（皇马）", "243.7", "166", "25/30", "1", "140", "0.57"),
    ("内马尔（巴萨/巴黎）", "195.8", "140", "30/35", "7", "103", "0.53"),
)
CONVERSION = (
    ("哈兰德", "erling_haaland", 424, 103),
    ("苏亚雷斯", "luis_suarez", 750, 163),
    ("莱万", "robert_lewandowski", 1249, 237),
    ("内马尔", "neymar", 575, 103),
    ("梅西", "lionel_messi", 1103, 195),
    ("凯恩", "harry_kane", 1195, 206),
    ("本泽马", "karim_benzema", 839, 140),
    ("C罗", "cristiano_ronaldo", 1265, 177),
)


def yahei_font() -> font_manager.FontProperties:
    override = os.environ.get("STRIKER_YAHEI_FONT")
    if override:
        path = Path(override).expanduser()
    else:
        system_font = Path(os.environ.get("WINDIR", "C:/Windows")) / "Fonts" / "msyh.ttc"
        path = system_font if system_font.is_file() else Path(font_manager.findfont(FONT, fallback_to_default=False))
    return font_manager.FontProperties(fname=path)


def render_formula(path: Path, equation: str, height: float, max_width: float,
                   *, font_size: float | None = None, color: str = INK) -> Path:
    pad = .035
    with plt.rc_context({"mathtext.fontset": "stix"}):
        fig = plt.figure(figsize=(max_width, height), dpi=FORMULA_DPI)
        text = fig.text(0, 0, equation, va="baseline", color=f"#{color}", fontsize=25)
        bounds = text.get_window_extent().transformed(fig.dpi_scale_trans.inverted())
        scale = min((height - 2 * pad) / bounds.height, (max_width - 2 * pad) / bounds.width)
        text.set_fontsize(25 * scale if font_size is None else min(25 * scale, font_size))
        fig.savefig(path, transparent=True, bbox_inches="tight", pad_inches=pad)
        plt.close(fig)
    return path


def render_decomposition(path: Path, chinese_font: font_manager.FontProperties) -> Path:
    terms = (
        (r"$G_{\mathrm{np}} - \mathrm{xxG} =$", INK, None),
        (r"$(\mathrm{xG}_{\mathrm{off}} - \mathrm{xxG}_{\mathrm{off}})$", OFF, "无球创造"),
        ("$+$", INK, None),
        (r"$(\mathrm{xG}_{\mathrm{on}} - \mathrm{xxG}_{\mathrm{on}})$", ON, "有球自创"),
        ("$+$", INK, None),
        (r"$(G_{\mathrm{np}} - \mathrm{xG})$", FIN, "射门把握"),
    )
    with plt.rc_context({"mathtext.fontset": "stix"}):
        props = font_manager.FontProperties(size=33)
        parser = MathTextParser("path")
        widths = [parser.parse(term, dpi=72, prop=props).width / 72 for term, _, _ in terms]
        gap = 0.20
        total = sum(widths) + gap * (len(terms) - 1)
        height = 1.21
        fig = plt.figure(figsize=(total, height))
        ax = fig.add_axes((0, 0, 1, 1))
        ax.set(xlim=(0, total), ylim=(0, height))
        ax.set_axis_off()
        x = 0.0
        for (term, color, label), width in zip(terms, widths):
            ax.text(x, .84, term, fontproperties=props, va="baseline", color=f"#{color}")
            if label:
                left, center, right = x + 0.06, x + width / 2, x + width - 0.06
                vertices = [
                    (left, .63), (left, .53), (left + .09, .53), (left + .13, .53),
                    (center - .17, .53),
                    (center - .07, .53), (center - .03, .50), (center, .43),
                    (center + .03, .50), (center + .07, .53), (center + .17, .53),
                    (right - .13, .53),
                    (right - .09, .53), (right, .53), (right, .63),
                ]
                cubic = [MplPath.CURVE4] * 3
                codes = [MplPath.MOVETO, *cubic, MplPath.LINETO, *cubic, *cubic, MplPath.LINETO, *cubic]
                ax.add_patch(PathPatch(MplPath([(vx, vy + .04) for vx, vy in vertices], codes),
                                       facecolor="none", edgecolor=f"#{color}", lw=1.15))
                ax.text(center, .12, label, fontproperties=chinese_font, fontsize=16, color=f"#{color}", ha="center")
            x += width + gap
        fig.savefig(path, dpi=FORMULA_DPI, transparent=True, bbox_inches="tight", pad_inches=.045)
        plt.close(fig)
    return path


def circle_avatar(path: Path) -> Image.Image:
    with Image.open(path) as source:
        image = ImageOps.fit(source.convert("RGBA"), (160, 160), Image.Resampling.LANCZOS)
    mask = Image.new("L", image.size)
    ImageDraw.Draw(mask).ellipse((0, 0, 159, 159), fill=255)
    image.putalpha(ImageChops.multiply(mask, image.getchannel("A")))
    return image


def find_rscript() -> str:
    command = shutil.which("Rscript.exe" if os.name == "nt" else "Rscript")
    if command:
        return command
    if os.name == "nt":
        root = Path(os.environ.get("ProgramFiles", "C:/Program Files")) / "R"
        candidates = [path for path in root.glob("*/bin/Rscript.exe") if path.is_file()]
        if candidates:
            def version(path: Path) -> tuple[int, ...]:
                return tuple(int(part) for part in path.parents[1].name.removeprefix("R-").split(".")
                             if part.isdecimal())

            return str(max(candidates, key=version))
    raise FileNotFoundError("Rscript was not found on PATH or in Program Files/R.")


def render_scatters(temp: Path) -> None:
    env = os.environ.copy()
    if os.name == "nt":
        # Windows R uses UCRT locale names, including for UTF-8 user library paths.
        env["LC_ALL"] = ".UTF-8"
    subprocess.run([find_rscript(), "--vanilla", str(ROOT / "scripts/render_ppt_scatters.R"), str(temp)],
                   cwd=ROOT, env=env, check=True)
    for name in SLIDE_SCATTERS:
        with Image.open(temp / f"{name}.png") as image:
            image.verify()


# The deck uses native DrawingML text, shapes, and a table. PNG parts are stored
# byte-for-byte, so the package writer neither recompresses nor resamples them.
PML = "http://schemas.openxmlformats.org/presentationml/2006/main"
DML = "http://schemas.openxmlformats.org/drawingml/2006/main"
TABLE_URI = "http://schemas.openxmlformats.org/drawingml/2006/table"
REL = "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
PKG_REL = "http://schemas.openxmlformats.org/package/2006/relationships"
CT = "http://schemas.openxmlformats.org/package/2006/content-types"
NS = f'xmlns:p="{PML}" xmlns:a="{DML}" xmlns:r="{REL}"'
GROUP = ('<p:nvGrpSpPr><p:cNvPr id="1" name=""/><p:cNvGrpSpPr/><p:nvPr/></p:nvGrpSpPr>'
         '<p:grpSpPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="0" cy="0"/>'
         '<a:chOff x="0" y="0"/><a:chExt cx="0" cy="0"/></a:xfrm></p:grpSpPr>')
COLOR_MAP = ('bg1="lt1" tx1="dk1" bg2="lt2" tx2="dk2" accent1="accent1" accent2="accent2" '
             'accent3="accent3" accent4="accent4" accent5="accent5" accent6="accent6" hlink="hlink" folHlink="folHlink"')


def emu(inches: float) -> int:
    return round(inches * 914400)


def solid(color: str) -> str:
    return f'<a:solidFill><a:srgbClr val="{color}"/></a:solidFill>'


def transform(tag: str, x: float, y: float, width: float, height: float) -> str:
    return (f'<{tag}><a:off x="{emu(x)}" y="{emu(y)}"/>'
            f'<a:ext cx="{emu(width)}" cy="{emu(height)}"/></{tag}>')


def paragraph(value: str, size: float, color: str, bold: bool, align: str, line_height: float,
              emphasis: str = "", hyperlink: str = "") -> str:
    fonts = f'<a:latin typeface="{FONT}"/><a:ea typeface="{FONT}"/><a:cs typeface="{FONT}"/>'
    props = f'lang="zh-CN" sz="{round(size * 100)}"'
    runs = []
    parts = ((emphasis, True, INK), (value, bold, color)) if emphasis else ((value, bold, color),)
    for segment, weight, paint in parts:
        runs.append(f'<a:r><a:rPr {props} b="{int(weight)}">{solid(paint)}{fonts}{hyperlink}</a:rPr>'
                    f'<a:t xml:space="preserve">{escape(segment)}</a:t></a:r>')
    return (f'<a:p><a:pPr algn="{align}"><a:lnSpc><a:spcPts val="{round(line_height * 100)}"/>'
            f'</a:lnSpc><a:buNone/></a:pPr>{"".join(runs)}<a:endParaRPr {props} b="{int(bold)}"/></a:p>')


def rich_paragraph(runs_spec: tuple[tuple[str, float, str, bool, str], ...],
                   align: str, line_height: float) -> str:
    fonts = f'<a:latin typeface="{FONT}"/><a:ea typeface="{FONT}"/><a:cs typeface="{FONT}"/>'
    runs = []
    last_sz, last_bold = 14, False
    for segment, size, paint, weight, hyperlink in runs_spec:
        last_sz, last_bold = size, weight
        props = f'lang="zh-CN" sz="{round(size * 100)}"'
        runs.append(f'<a:r><a:rPr {props} b="{int(weight)}">{solid(paint)}{fonts}{hyperlink}</a:rPr>'
                    f'<a:t xml:space="preserve">{escape(segment)}</a:t></a:r>')
    end_props = f'lang="zh-CN" sz="{round(last_sz * 100)}"'
    return (f'<a:p><a:pPr algn="{align}"><a:lnSpc><a:spcPts val="{round(line_height * 100)}"/>'
            f'</a:lnSpc><a:buNone/></a:pPr>{"".join(runs)}<a:endParaRPr {end_props} b="{int(last_bold)}"/></a:p>')


class Slide:
    def __init__(self, deck: Deck) -> None:
        self.deck = deck
        self.shapes: list[str] = []
        self.links = [("slideLayout", "../slideLayouts/slideLayout1.xml")]

    def add_shape(self, name: str, x: float, y: float, width: float, height: float,
                  fill: str | None = None, geometry: str = "rect", body: str = "") -> None:
        shape_id = len(self.shapes) + 2
        self.shapes.append(
            f'<p:sp><p:nvSpPr><p:cNvPr id="{shape_id}" name={quoteattr(name)}/>'
            f'<p:cNvSpPr txBox="{int(bool(body))}"/><p:nvPr/></p:nvSpPr>'
            f'<p:spPr>{transform("a:xfrm", x, y, width, height)}'
            f'<a:prstGeom prst="{geometry}"><a:avLst/></a:prstGeom>'
            f'{solid(fill) if fill else "<a:noFill/>"}<a:ln><a:noFill/></a:ln></p:spPr>{body}</p:sp>'
        )

    def text(self, value: str, x: float, y: float, width: float, height: float, size: float,
             *, color: str = INK, bold: bool = False, align: str = "l", anchor: str = "t",
             line_height: float | None = None, name: str = "Text", wrap: bool = True,
             emphasis: str = "", url: str = "", fill: str | None = None) -> None:
        hyperlink = ""
        if url:
            self.links.append(("hyperlink", url))
            hyperlink = f'<a:hlinkClick r:id="rId{len(self.links)}"/>'
        paragraphs = "".join(
            paragraph(line, size, color, bold, align, line_height or size * 1.30,
                      emphasis if i == 0 else "", hyperlink)
            for i, line in enumerate(value.split("\n"))
        )
        body = (f'<p:txBody><a:bodyPr wrap="{"square" if wrap else "none"}" anchor="{anchor}" '
                'lIns="0" tIns="0" rIns="0" bIns="0"><a:noAutofit/></a:bodyPr>'
                f'<a:lstStyle/>{paragraphs}</p:txBody>')
        self.add_shape(name, x, y, width, height, fill=fill, body=body)

    def rich_text(self, lines: tuple[tuple[tuple[str, float, str, bool], ...], ...],
                  x: float, y: float, width: float, height: float,
                  *, align: str = "l", anchor: str = "t", line_height: float = 20,
                  name: str = "Rich text", wrap: bool = True) -> None:
        paragraphs = "".join(
            rich_paragraph(tuple((seg, sz, col, bld, "") for seg, sz, col, bld in line), align, line_height)
            for line in lines
        )
        body = (f'<p:txBody><a:bodyPr wrap="{"square" if wrap else "none"}" anchor="{anchor}" '
                'lIns="0" tIns="0" rIns="0" bIns="0"><a:noAutofit/></a:bodyPr>'
                f'<a:lstStyle/>{paragraphs}</p:txBody>')
        self.add_shape(name, x, y, width, height, body=body)

    def picture(self, path: Path, x: float, y: float, max_w: float, max_h: float,
                *, align: str = "center", alt: str = "") -> None:
        with Image.open(path) as image:
            pixel_w, pixel_h = image.size
        scale = min(max_w / pixel_w, max_h / pixel_h)
        width, height = pixel_w * scale, pixel_h * scale
        x += {"left": 0, "center": (max_w - width) / 2, "right": max_w - width}[align]
        y += (max_h - height) / 2
        assert x >= 0 and y >= 0 and x + width <= W + 1e-9 and y + height <= H + 1e-9, path
        media_id = self.deck.add_media(path)
        self.links.append(("image", f"../media/image{media_id}.png"))
        self.shapes.append(
            f'<p:pic><p:nvPicPr><p:cNvPr id="{len(self.shapes) + 2}" name={quoteattr(path.stem)} '
            f'descr={quoteattr(alt or path.stem)}/><p:cNvPicPr><a:picLocks noChangeAspect="1"/>'
            f'</p:cNvPicPr><p:nvPr/></p:nvPicPr><p:blipFill><a:blip r:embed="rId{len(self.links)}"/>'
            f'<a:stretch><a:fillRect/></a:stretch></p:blipFill><p:spPr>{transform("a:xfrm", x, y, width, height)}'
            '<a:prstGeom prst="rect"><a:avLst/></a:prstGeom></p:spPr></p:pic>'
        )

    def player_table(self) -> None:
        widths = (3.00, 1.42, 1.32, 1.34, 1.18, 1.95, 1.76)
        rows = (("球员", "出场 M90", "总进球", "点球", "任意球", "非点球 G_np", "npG/90"), *PLAYER_TOTALS)
        row_height = .46
        table_rows = []
        for r, row in enumerate(rows):
            cells = []
            for c, value in enumerate(row):
                border = {side: "<a:noFill/>" for side in ("L", "R", "T", "B", "TlToBr", "BlToTr")}
                if r == 0:
                    border["T"] = border["B"] = solid(RULE)
                if r == 1:
                    border["T"] = solid(RULE)
                if r == len(rows) - 1:
                    border["B"] = solid(RULE)
                borders = "".join(f'<a:ln{side} w="{emu(.009)}">{fill}</a:ln{side}>' for side, fill in border.items())
                color = ON if c == 6 and r else (SLATE if r == 0 else INK)
                size = 14.5 if r == 0 else 15.5
                content = paragraph(value, size, color, r == 0 or c == 6, "l" if c == 0 else "r", 21)
                cells.append(f'<a:tc><a:txBody><a:bodyPr/><a:lstStyle/>{content}</a:txBody>'
                             f'<a:tcPr marL="{emu(.16)}" marR="{emu(.16)}" marT="0" marB="0" anchor="ctr">'
                             f'{borders}{solid(MIST if r == 0 else WHITE)}</a:tcPr></a:tc>')
            table_rows.append(f'<a:tr h="{emu(row_height)}">{"".join(cells)}</a:tr>')
        columns = "".join(f'<a:gridCol w="{emu(width)}"/>' for width in widths)
        self.shapes.append(
            f'<p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id="{len(self.shapes) + 2}" name="球员基础数据"/>'
            f'<p:cNvGraphicFramePr/><p:nvPr/></p:nvGraphicFramePr>'
            f'{transform("p:xfrm", (W - sum(widths)) / 2, 1.22, sum(widths), row_height * len(rows))}'
            f'<a:graphic><a:graphicData uri="{TABLE_URI}"><a:tbl><a:tblPr/><a:tblGrid>{columns}</a:tblGrid>'
            f'{"".join(table_rows)}</a:tbl></a:graphicData></a:graphic></p:graphicFrame>'
        )

    def xml(self) -> str:
        return (f'<p:sld {NS}><p:cSld><p:bg><p:bgPr>{solid(WHITE)}<a:effectLst/></p:bgPr></p:bg>'
                f'<p:spTree>{GROUP}{"".join(self.shapes)}</p:spTree></p:cSld>'
                '<p:clrMapOvr><a:masterClrMapping/></p:clrMapOvr></p:sld>')


def relationships(links: list[tuple[str, str]]) -> str:
    entries = []
    for i, (kind, target) in enumerate(links, start=1):
        mode = ' TargetMode="External"' if kind == "hyperlink" else ""
        entries.append(f'<Relationship Id="rId{i}" Type="{REL}/{kind}" Target={quoteattr(target)}{mode}/>')
    return f'<Relationships xmlns="{PKG_REL}">{"".join(entries)}</Relationships>'


def theme_xml() -> str:
    colors = dict(dk1=INK, lt1=WHITE, dk2=SECONDARY, lt2=MIST, accent1=OFF, accent2=ON, accent3=FIN,
                  accent4=SPECIAL, accent5=STAR, accent6=SLATE, hlink=ON, folHlink=SPECIAL)
    palette = "".join(f'<a:{key}><a:srgbClr val="{value}"/></a:{key}>' for key, value in colors.items())
    fonts = f'<a:latin typeface="{FONT}"/><a:ea typeface="{FONT}"/><a:cs typeface="{FONT}"/>'
    paint = '<a:solidFill><a:schemeClr val="phClr"/></a:solidFill>'
    lines = "".join(f'<a:ln w="{width}">{paint}</a:ln>' for width in (6350, 12700, 19050))
    return (f'<a:theme xmlns:a="{DML}" name="杂志风"><a:themeElements>'
            f'<a:clrScheme name="杂志风">{palette}</a:clrScheme><a:fontScheme name="{FONT}">'
            f'<a:majorFont>{fonts}</a:majorFont><a:minorFont>{fonts}</a:minorFont></a:fontScheme>'
            f'<a:fmtScheme name="Plain"><a:fillStyleLst>{paint * 3}</a:fillStyleLst><a:lnStyleLst>{lines}</a:lnStyleLst>'
            f'<a:effectStyleLst>{"<a:effectStyle><a:effectLst/></a:effectStyle>" * 3}</a:effectStyleLst>'
            f'<a:bgFillStyleLst>{paint * 3}</a:bgFillStyleLst></a:fmtScheme></a:themeElements></a:theme>')


class Deck:
    def __init__(self) -> None:
        self.slides: list[Slide] = []
        self.media: list[Path] = []

    def add_media(self, path: Path) -> int:
        self.media.append(path)
        return len(self.media)

    def slide(self, title: str | None = None, *, title_y: float = .43, title_width: float = 8.2) -> Slide:
        slide = Slide(self)
        self.slides.append(slide)
        if title:
            slide.text(title, MARGIN, title_y, title_width, .61, 31, bold=True, name="Title", wrap=False)
        return slide

    def save(self, path: Path) -> None:
        content_prefix = "application/vnd.openxmlformats-officedocument."
        parts = {
            "/ppt/presentation.xml": "presentationml.presentation.main",
            "/ppt/slideMasters/slideMaster1.xml": "presentationml.slideMaster",
            "/ppt/slideLayouts/slideLayout1.xml": "presentationml.slideLayout",
            "/ppt/theme/theme1.xml": "theme",
        }
        parts.update({f"/ppt/slides/slide{i}.xml": "presentationml.slide" for i in range(1, len(self.slides) + 1)})
        overrides = "".join(f'<Override PartName="{name}" ContentType="{content_prefix}{kind}+xml"/>'
                            for name, kind in parts.items())
        slide_ids = "".join(f'<p:sldId id="{255 + i}" r:id="rId{i + 1}"/>' for i in range(1, len(self.slides) + 1))
        with ZipFile(path, "w") as package:
            def write(name: str, content: str | bytes) -> None:
                info = ZipInfo(name)
                info.compress_type = ZIP_STORED if name.endswith(".png") else ZIP_DEFLATED
                if isinstance(content, str):
                    content = ('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' + content).encode("utf-8")
                package.writestr(info, content)

            write("[Content_Types].xml", f'<Types xmlns="{CT}">'
                  '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>'
                  '<Default Extension="xml" ContentType="application/xml"/><Default Extension="png" ContentType="image/png"/>'
                  f'{overrides}</Types>')
            write("_rels/.rels", relationships([("officeDocument", "ppt/presentation.xml")]))
            write("ppt/presentation.xml", f'<p:presentation {NS}><p:sldMasterIdLst>'
                  '<p:sldMasterId id="2147483648" r:id="rId1"/></p:sldMasterIdLst>'
                  f'<p:sldIdLst>{slide_ids}</p:sldIdLst><p:sldSz cx="{emu(W)}" cy="{emu(H)}"/>'
                  '<p:notesSz cx="6858000" cy="9144000"/></p:presentation>')
            write("ppt/_rels/presentation.xml.rels", relationships(
                [("slideMaster", "slideMasters/slideMaster1.xml")]
                + [("slide", f"slides/slide{i}.xml") for i in range(1, len(self.slides) + 1)]))
            write("ppt/slideMasters/slideMaster1.xml", f'<p:sldMaster {NS}><p:cSld name="Magazine">'
                  f'<p:spTree>{GROUP}</p:spTree></p:cSld><p:clrMap {COLOR_MAP}/><p:sldLayoutIdLst>'
                  '<p:sldLayoutId id="2147483649" r:id="rId1"/></p:sldLayoutIdLst></p:sldMaster>')
            write("ppt/slideMasters/_rels/slideMaster1.xml.rels", relationships([
                ("slideLayout", "../slideLayouts/slideLayout1.xml"), ("theme", "../theme/theme1.xml")]))
            write("ppt/slideLayouts/slideLayout1.xml", f'<p:sldLayout {NS} type="blank" preserve="1">'
                  f'<p:cSld name="Blank"><p:spTree>{GROUP}</p:spTree></p:cSld>'
                  '<p:clrMapOvr><a:masterClrMapping/></p:clrMapOvr></p:sldLayout>')
            write("ppt/slideLayouts/_rels/slideLayout1.xml.rels", relationships([
                ("slideMaster", "../slideMasters/slideMaster1.xml")]))
            write("ppt/theme/theme1.xml", theme_xml())
            for i, slide in enumerate(self.slides, start=1):
                write(f"ppt/slides/slide{i}.xml", slide.xml())
                write(f"ppt/slides/_rels/slide{i}.xml.rels", relationships(slide.links))
            for i, image in enumerate(self.media, start=1):
                write(f"ppt/media/image{i}.png", image.read_bytes())


def page_number(slide: Slide, number: int) -> None:
    slide.text(f"{number:02} / {PAGE_COUNT}", W - 1.10, 7.29, .86, .19, 9,
               color=FOLIO, align="r", anchor="ctr", name="Page number")


def source_note(slide: Slide, sources: str = "understat.com") -> None:
    slide.text(f"数据来源：{sources}", MARGIN, 7.29, 7, .19, 8.5,
               color=FOLIO, anchor="ctr", name="Data source")


def panel(slide: Slide, x: float, y: float, width: float, height: float, color: str,
          *, border: str = "left", accent_pt: float = 3) -> None:
    slide.add_shape("Panel", x, y, width, height, MIST)
    thickness = accent_pt / 72
    rule_width, rule_height = (thickness, height) if border == "left" else (width, thickness)
    slide.add_shape("Panel accent", x, y, rule_width, rule_height, color)


def bullet(slide: Slide, value: str, x: float, y: float, width: float, height: float,
           size: float, *, emphasis: str = "") -> None:
    slide.text("•", x, y, .18, .34, size, color=SECONDARY)
    slide.text(value, x + .24, y, width - .24, height, size, color=SLATE,
               line_height=size * 1.42, emphasis=emphasis)


def accent_line(slide: Slide, y: float) -> None:
    segment = .69
    for i, color in enumerate((OFF, ON, FIN)):
        slide.add_shape("Semantic accent", (W - segment * 3) / 2 + i * segment, y, segment, .023, color)


def place_formula(slide: Slide, temp: Path, name: str, equation: str,
                  x: float, y: float, width: float, height: float, *, align: str = "center",
                  font_size: float | None = None, color: str = INK) -> None:
    path = render_formula(temp / f"{name}.png", equation, height, width, font_size=font_size, color=color)
    slide.picture(path, x, y, width, height, align=align, alt=equation)


def hairline(slide: Slide, x: float, y: float, width: float, *, vertical: bool = False) -> None:
    if vertical:
        slide.add_shape("Divider", x, y, .009, width, RULE)
    else:
        slide.add_shape("Divider", x, y, width, .009, RULE)


def banner_transition(slide: Slide, lead: str, main: str, arrow_target: str) -> None:
    y = 5.78
    panel(slide, MARGIN, y, CONTENT_W, 1.09, ON)
    slide.text(lead, .82, y + .17, CONTENT_W - .48, .30, 15, color=SECONDARY, anchor="ctr")
    slide.rich_text(
        (((main, 17.5, INK, True), (f"  → {arrow_target}", 17.5, ON, True)),),
        .82, y + .55, CONTENT_W - .48, .35, anchor="ctr", line_height=24, name="Transition",
    )


def cover(deck: Deck) -> None:
    slide = deck.slide()
    slide.text("如何科学衡量前锋的终结能力", 1.20, 2.62, W - 2.40, .86, 40,
               bold=True, align="ctr", anchor="ctr", name="Title")
    accent_line(slide, 3.74)
    slide.text("2014/15–2023/24 五大联赛 · 428,352 脚射门 · 264,002 次出场",
               .85, 4.02, W - 1.70, .46, 14, color=SECONDARY, align="ctr", anchor="ctr", name="Dataset coverage")


def basic_metrics(deck: Deck, temp: Path) -> None:
    slide = deck.slide("基础数据：总进球 → npG/90")
    place_formula(slide, temp, "npg90", r"$\mathrm{npG}_{90} = G_{\mathrm{np}} / M_{90}$",
                  9.00, .50, 3.75, .48, align="right")
    slide.player_table()
    banner_transition(
        slide,
        "折算每 90 分钟并剔除点球与任意球，消除出场时长和点球权干扰",
        "进球多，究竟是因为机会多还是把握强？",
        "射门转化率",
    )
    source_note(slide, "understat.com · fbref.com")

    slide = deck.slide("射门转化率")
    place_formula(slide, temp, "conversion-formula", r"$\mathrm{ConvRate} = G_{\mathrm{np}} / S_{\mathrm{np}}$",
                  9.00, .50, 3.75, .45, align="right")
    conversion_chart(slide, temp)
    banner_transition(
        slide,
        "转化率把小禁区推空门与禁区外远射同等计为 1 次射门，越敢远射越吃亏",
        "需先估计每脚射门在联盟平均水平下的进球概率",
        "预期进球（xG）",
    )
    source_note(slide)


def conversion_chart(slide: Slide, temp: Path) -> None:
    origin, bar_scale = 2.58, .334  # inches per percentage point
    for tick in range(0, 26, 5):
        x = origin + tick * bar_scale
        slide.add_shape("Gridline", x, 1.24, .008, 3.97, RULE)
        slide.text(f"{tick}%", x - .28, 5.25, .56, .23, 11, color=SECONDARY, align="ctr")

    for i, (name, avatar, shots, goals) in enumerate(CONVERSION):
        color = SPECIAL if avatar in ("lionel_messi", "cristiano_ronaldo") else SLATE
        percent = 100 * goals / shots
        center = 1.49 + .496 * i
        path = temp / f"{avatar}.png"
        circle_avatar(AVATARS / path.name).save(path)
        slide.picture(path, .79, center - .205, .41, .41, alt=name)
        slide.text(name, 1.34, center - .19, 1.12, .38, 15, color=color, anchor="ctr")
        width = percent * bar_scale
        slide.add_shape(f"{name} conversion bar", origin, center - .132, width, .264, color)
        slide.text(f"{percent:.1f}%（{shots} 射）", origin + width + .15, center - .18, 1.80, .36, 14.5,
                   color=color, anchor="ctr", wrap=False, fill=WHITE, name="Conversion value")


def expected_goals(deck: Deck, temp: Path) -> None:
    slide = deck.slide("预期进球（xG）", title_y=.26, title_width=4.8)
    slide.text("按射门位置、部位与来球方式，估计平均进球概率",
               MARGIN, .94, 4.85, .32, 14, color=SECONDARY)
    place_formula(slide, temp, "xg-logit", r"$\ln\frac{p_i}{1 - p_i} = \beta_0 + \mathbf{x}_i^\top \boldsymbol{\beta}$",
                  MARGIN, 1.34, 4.55, .60, align="left")
    features = (
        ("几何样条：", "距离 / 张角自然三次样条（df = 7, 6）"),
        ("部位与情境：", "头球、角球及定位球配合"),
        ("物理交互：", "头球 × 距离 / 张角衰减交互"),
        ("前置动作：", "10 类来球方式（传球 / 传中 / 直塞 / 补射 / 过人等）"),
    )
    for i, (lead, desc) in enumerate(features):
        bullet(slide, desc, 5.75, .32 + i * .43, 7.00, .34, 14.5, emphasis=lead)
    slide.picture(temp / "fig03c.png", (W - 12.06) / 2, 2.26, 12.06, 4.64,
                  alt="Understat xG 与参考 My_xG 散点对照，框内标注逐脚和球员累计相关")
    source_note(slide)

    slide = deck.slide("xG 的缺陷")
    panel(slide, MARGIN, 1.30, 4.84, 1.08, SPECIAL)
    slide.rich_text(
        ((("C罗 ", 14.5, SLATE, True), ("177 球", 19.5, INK, True),
          ("  ·  ", 16, SECONDARY, False), ("G − xG = +3.8", 19.5, SPECIAL, True)),),
        .82, 1.46, 4.44, .40, anchor="ctr", line_height=26, name="CR7 paradox",
    )
    slide.text("高产射手难道只是“吃饼”？", .82, 1.94, 4.40, .30, 14, color=SECONDARY)
    place_formula(slide, temp, "xg-conditional", r"$\mathrm{xG}_i = \mathbb{P}(Y_i = 1 \mid S_i = 1,\, \mathbf{x}_i)$",
                  MARGIN, 2.60, 4.76, .42, align="left")
    slide.text("核心盲区｜忽略机会创造", MARGIN, 3.24, 4.84, .32, 16, bold=True)
    slide.text("xG 只看起脚之后；多造一脚射门同时抬高 G 与 xG，\n在差值中彻底抵消。",
               MARGIN, 3.62, 4.84, .62, 14.5, color=SLATE, line_height=21, wrap=False)
    slide.text("次要干扰", MARGIN, 4.42, 4.84, .30, 14.5, bold=True, color=SECONDARY)
    slide.text("样本有限时的二项抽样波动（右图 95% 置信带）；\n射门脚法与门将运气混同。",
               MARGIN, 4.77, 4.84, .58, 13.5, color=SECONDARY, line_height=20)
    panel(slide, MARGIN, 5.68, 4.84, .94, OFF)
    slide.rich_text(
        ((("→ ", 15.5, OFF, True), ("建立同条件下的平均机会基准（xxG）", 15.5, INK, True)),),
        .82, 5.81, 4.44, .32, line_height=21, name="xxG lead-in",
    )
    slide.text("才能单独度量“多创造了多少机会”", .82, 6.19, 4.44, .30, 13.5, color=SECONDARY)
    slide.picture(temp / "fig01.png", 5.66, 1.05, 7.16, 5.70,
                  alt="累计超额终结与累计 xG 散点图，含 95% 随机带")
    source_note(slide)


def benchmark(deck: Deck, temp: Path, font: font_manager.FontProperties) -> None:
    slide = deck.slide("xxG 与三分解")
    panel(slide, MARGIN, 1.36, CONTENT_W, 1.00, OFF, accent_pt=6)
    slide.rich_text(
        (
            (("什么是 xxG?  ", 18, OFF, True),
             ("同等场上位置与比赛环境下，联盟平均球员的预期进球基准；", 18, SLATE, False)),
            (("用 ", 18, SLATE, False), ("xG − xxG", 18, INK, True),
             (" 即可测出多创造了多少机会。", 18, SLATE, False)),
        ),
        .82, 1.36, CONTENT_W - .48, 1.00, anchor="ctr", line_height=25, name="xxG definition",
    )
    formula = render_decomposition(temp / "xxg-decomposition.png", font)
    slide.picture(formula, MARGIN, 2.76, CONTENT_W, 1.36,
                  alt="G_np − xxG = (xG_off − xxG_off) + (xG_on − xxG_on) + (G_np − xG)，即无球创造、有球自创和射门把握")
    cards = (
        (OFF, "I. 无球创造", "靠跑位抢出补射、争顶与接队友\n传球 / 传中 / 直塞直接起脚"),
        (ON, "II. 有球自创", "靠过人摆脱、抢断反击\n自行撕开空间起脚"),
        (FIN, "III. 射门把握", "起脚后的终结精准度（G_np − xG）\n三项严格相加等于净超额进球"),
    )
    gap = .26
    width = (CONTENT_W - 2 * gap) / 3
    for i, (color, heading, detail) in enumerate(cards):
        x = MARGIN + i * (width + gap)
        panel(slide, x, 4.66, width, 2.08, color, border="top")
        slide.text(heading, x + .16, 4.93, width - .24, .40, 20, bold=True, color=color, name="Panel heading")
        slide.text(detail, x + .16, 5.46, width - .24, .85, 16, color=SLATE, line_height=23, wrap=False)

    slide = deck.slide("基准模型：比赛级 PPML")
    card_gap = .26
    card_width = (CONTENT_W - card_gap) / 2
    right_card = MARGIN + card_width + card_gap
    panel(slide, MARGIN, 1.18, card_width, 1.97, ON, border="top", accent_pt=2.5)
    panel(slide, right_card, 1.18, card_width, 1.97, OFF, border="top", accent_pt=2.5)
    slide.text("① 分别拟合无球 / 有球比赛级均值", .78, 1.36, card_width - .40, .32, 14,
               color=ON, bold=True, name="PPML step 1")
    slide.text("② 拟极大似然估计 → 累加得到 xxG", right_card + .20, 1.36, card_width - .40, .32, 14,
               color=OFF, bold=True, name="PPML step 2")
    equation = (r"$\ln \mu_{ij}^{(k)} = \ln\!\left(\frac{t_{ij}}{90}\right) + "
                r"\mathbf{x}_{ij}^\top \boldsymbol{\beta}^{(k)} + \alpha_{c(ij)}^{(k)},"
                r"\quad k \in \{\mathrm{off},\, \mathrm{on}\}$")
    response = (r"$Y_{ij}^{(\mathrm{off})} = \mathrm{xG}_{\mathrm{off},ij},"
                r"\quad Y_{ij}^{(\mathrm{on})} = \mathrm{xG}_{\mathrm{on},ij},"
                r"\quad \mu_{ij}^{(k)} = \mathbb{E}[Y_{ij}^{(k)}]$")
    objective = (r"$\hat{\boldsymbol{\theta}}^{(k)} = \arg\max_{\boldsymbol{\beta},\boldsymbol{\alpha}} "
                 r"\sum_{i,j}\!\left(Y_{ij}^{(k)}\ln\mu_{ij}^{(k)} - \mu_{ij}^{(k)}\right)$")
    prediction = (r"$\mathrm{xxG}_{ij}^{(k)} = \hat{\mu}_{ij}^{(k)},"
                  r"\qquad \mathrm{xxG}_{i} = \sum_{j}\!\left(\hat{\mu}_{ij}^{(\mathrm{off})}"
                  r" + \hat{\mu}_{ij}^{(\mathrm{on})}\right)$")
    place_formula(slide, temp, "ppml-equation", equation, .76, 1.76, card_width - .36, .63)
    place_formula(slide, temp, "ppml-objective", objective, right_card + .18, 1.76, card_width - .36, .63)
    subline_y = 2.47
    response_x = 1.65
    slide.text("拟合对象:", .76, subline_y + .02, .87, .36, 14, anchor="ctr", wrap=False)
    for name, subline, x, width, align, color in (
        ("ppml-response", response, response_x, MARGIN + card_width - response_x - .16, "left", INK),
        ("ppml-xxg", prediction, right_card, card_width, "center", OFF),
    ):
        path = render_formula(temp / f"{name}.png", subline, .63, width, font_size=18, color=color)
        # Use the rendered height to preserve the shared formula font size.
        with Image.open(path) as image:
            height = image.height / FORMULA_DPI
        slide.picture(path, x, subline_y, width, height, align=align, alt=subline)
    hairline(slide, W / 2, 3.48, 3.22, vertical=True)
    slide.rich_text(
        ((("模型输入与验证   ", 18, INK, True), ("264,002 次出场 · 18,083 场", 13, SECONDARY, False)),),
        MARGIN, 3.48, 5.95, .42, anchor="ctr", line_height=24, name="Left heading",
    )
    slide.text("为何选用 PPML", 6.96, 3.48, 5.79, .42, 18, bold=True, anchor="ctr", name="Right heading")
    model_inputs = (
        ("首发角色：", "赛前 6 位置权重 + 阵型（替补取个人常态）"),
        ("逐场环境：", "主客场、双方控球、LMO 被射门量质"),
        ("交互与固定效应：", "角色 × 控球等交互 + 联赛赛季 FE"),
        ("留一验证：", "160 家俱乐部 LOCO-CV 样本外累加"),
    )
    rationale = (
        ("非负乘性：", "控球提升按各位置基础射门量同比例放大"),
        ("暴露偏置 ln(t/90)：", "防短出场速率方差爆炸，分组无偏"),
        ("拟似然一致：", "连续 xG 与自由离散度（φ ≠ 1）下仍一致"),
    )
    for i, (lead, desc) in enumerate(model_inputs):
        bullet(slide, desc, MARGIN, 4.04 + i * .70, 5.82, .62, 15, emphasis=lead)
    for i, (lead, desc) in enumerate(rationale):
        bullet(slide, desc, 6.96, 4.04 + i * .87, 5.79, .70, 15, emphasis=lead)


def results(deck: Deck, temp: Path) -> None:
    figures = [temp / f"{name}.png" for name in SLIDE_SCATTERS[2:]]
    figures.extend(FIGURES / name for name in ANALYSIS_FIGURES)
    for figure in figures:
        deck.slide().picture(figure, 0, 0, W, H)


def summary(deck: Deck) -> None:
    slide = deck.slide("总结与局限")
    slide.text("核心结论", MARGIN, 1.28, 5.91, .40, 20, bold=True, name="Panel heading")
    hairline(slide, 6.68, 1.28, 3.78, vertical=True)
    slide.text("方法局限", 6.96, 1.28, 5.78, .40, 20, bold=True, name="Panel heading")
    points = (
        (FIN, "只看 G − xG 会丢失真实进球差异，\n且混入大量随机波动与门将运气。"),
        (ON, "比赛级 PPML 基准让造机会\n与抓机会能力都能被刻画。"),
        (OFF, "梅罗站在长期锋线分布极值端却呈镜像路径。\n是不同类型的终结能力都极其优秀的球员。"),
    )
    limitations = (
        ("数据精度不足：", "主线仅用单场阵容与环境，缺少逐进攻回合的细粒度事件特征"),
        ("样本覆盖不足：", "仅覆盖 2014/15 起五大联赛，未纳入欧冠与梅罗早年巅峰期"),
        ("战术分工粒度：", "仅以控球与被射门刻画风格，难反映单点终结倾向与球队详细战术风格的影响"),
    )
    for i, ((color, value), (emphasis, detail)) in enumerate(zip(points, limitations), start=1):
        y = 1.94 + (i - 1) * 1.04
        circle = (MARGIN, y, .42, .42)
        slide.add_shape("Conclusion number background", *circle, MIST, geometry="ellipse")
        slide.text(str(i), *circle, 15, bold=True, color=color, align="ctr", anchor="ctr", name="Conclusion number")
        slide.text(value, 1.14, y, 5.35, .76, 18, line_height=25, wrap=False, name="Conclusion")
        bullet(slide, detail, 6.96, y, 5.78, .78, 18, emphasis=emphasis)
    panel(slide, MARGIN, 5.42, CONTENT_W, 1.36, SPECIAL)
    slide.text("延伸视角", .82, 5.54, 2.00, .34, 18, bold=True, color=SPECIAL)
    slide.rich_text(
        (
            (("终结只是衡量前锋的一个角度：球员的进球能力还可以来源于任意球能力，", 18, SLATE, False),),
            (("而支点能力、组织能力等其他战术价值亦未被完全刻画，", 18, SLATE, False),
             ("切勿被单方面的数据带偏。", 18, INK, True)),
        ),
        .82, 5.96, CONTENT_W - .48, .72, line_height=25, name="Closing perspective", wrap=False,
    )


def references(deck: Deck) -> None:
    slide = deck.slide()
    slide.text("数据来源与开源复现", MARGIN, .82, CONTENT_W, .68, 33,
               bold=True, align="ctr", anchor="ctr", name="Title")
    accent_line(slide, 1.66)
    hairline(slide, 6.66, 2.22, 4.42, vertical=True)

    slide.text("数据来源", .74, 2.22, 5.66, .40, 19, bold=True, name="Sources heading")
    sources = (
        ("understat.com", "2014/15–2023/24 五大联赛逐脚坐标、动作与原生 xG"),
        ("fbref.com", "球员出场分钟、年龄与 2018–2024 赛季 PSxG"),
        ("11footy", "逐场赛前阵型、首发位置与常规赛出场记录"),
        ("statsbomb.com", "2015/16 防守空间帧与进攻回合级微观校验"),
        ("fotmob.com", "欧战 PSxG 对照样本"),
    )
    for i, (source, detail) in enumerate(sources):
        y = 2.82 + i * .83
        slide.text(source, .74, y, 5.66, .30, 15, bold=True)
        slide.text(detail, .74, y + .32, 5.66, .36, 14, color=SLATE)

    right_x = 6.94
    slide.text("开源仓库与扩展内容", right_x, 2.22, 5.80, .40, 19, bold=True, name="Repo heading")
    url = "https://github.com/cold-coco-cola/striker-xg-xxg-analysis"
    slide.text(url, right_x, 2.82, 6.12, .32, 14.5, color=ON, bold=True, wrap=False, url=url, name="Repo URL")
    slide.text("限于课堂展示时间，本次仅聚焦主线思路与核心发现；\n完整复现代码及更多扩展分析均已在仓库公开：",
               right_x, 3.29, 5.80, .62, 14, color=SLATE, line_height=20.5)
    extras = (
        ("PSxG 拆解：", "分离前锋脚法增值与门将扑救运气"),
        ("数量 vs 选位质量：", "识别并扣减低质量远射水分"),
        ("稳健性与模型诊断：", "跨季重复性、1,238 对转会剥离与残差体检"),
        ("微观校验：", "StatsBomb 防守空间帧消融与 29.6 万回合模型"),
    )
    for i, (lead, desc) in enumerate(extras):
        bullet(slide, desc, right_x, 4.07 + i * .77, 5.80, .58, 14, emphasis=lead)


def build_directory() -> TemporaryDirectory:
    if os.name == "nt":
        # Python 3.13's private Windows ACL omits the restricted SID used by
        # some runners. Inherit the workspace ACL for this temporary folder.
        mkdir = os.mkdir
        with patch("tempfile._os.mkdir", side_effect=lambda path, mode: mkdir(path)):
            return TemporaryDirectory(prefix=".striker-build-", dir=ROOT)
    return TemporaryDirectory(prefix=".striker-build-", dir=ROOT)


def main() -> None:
    font = yahei_font()
    with build_directory() as folder:
        temp = Path(folder)
        render_scatters(temp)
        deck = Deck()
        cover(deck)
        basic_metrics(deck, temp)
        expected_goals(deck, temp)
        benchmark(deck, temp, font)
        results(deck, temp)
        summary(deck)
        references(deck)
        if len(deck.slides) != PAGE_COUNT:
            raise ValueError(f"Expected {PAGE_COUNT} slides, got {len(deck.slides)}.")
        for number, slide in enumerate(deck.slides[1:], start=2):
            page_number(slide, number)
        candidate = temp / OUTPUT.name
        deck.save(candidate)
        candidate.replace(OUTPUT)
    print(f"Built {OUTPUT.relative_to(ROOT).as_posix()} ({PAGE_COUNT} slides, 16:9)")


if __name__ == "__main__":
    main()
