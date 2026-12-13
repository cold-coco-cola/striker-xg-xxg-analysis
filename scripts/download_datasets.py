"""Resumable downloader for public top-tier football datasets.

Usage:
    python scripts/download_datasets.py --tier core
    python scripts/download_datasets.py --tier statsbomb_1516
    python scripts/download_datasets.py --tier 11footy
    python scripts/download_datasets.py --tier all --include-fbref-full-match
"""

from __future__ import annotations

import argparse
from concurrent.futures import ThreadPoolExecutor, as_completed
from hashlib import sha256
import json
import lzma
import os
from pathlib import Path
import re
import shutil
import threading
import time
from typing import Iterable
import zipfile

import requests

USER_AGENT = (
    "Mozilla/5.0 (Windows NT 10.0; Win64; x64) "
    "AppleWebKit/537.36 (KHTML, like Gecko) Chrome/120.0.0.0 Safari/537.36"
)

WORLDFOOTBALLR_RELEASE_BASE = "https://github.com/JaseZiv/worldfootballR_data/releases"
STATSBOMB_RAW_BASE = "https://raw.githubusercontent.com/hudl/open-data/master/data"
SKILLCORNER_RAW_BASE = "https://raw.githubusercontent.com/SkillCorner/opendata/master/data"

ELEVENFOOTY_RELEASE = (
    "https://github.com/fm-devlab/11footy-dataset/releases/download/"
    "11footy-2026-11-10/"
)
ELEVENFOOTY_ASSETS = {
    "england.premier-league": "a74e735c01a0f6da9b871ade0031573e212ba7f8be0698b29d240921aea0485f",
    "spain.la-liga": "37337e1195a178c6732775551eefa9ef9f875ceb7fd8fa91ac31174655501d49",
    "italy.serie-a": "bf9179e4ecb44afeea7c434c938730cf5aa714d17286996bafb4ddbe2fcfb09a",
    "germany.bundesliga": "0ad4307cf2e143ac47347fd3544f6b1384d7db78f4ad725828b6e4e4c7f037f0",
    "france.ligue-1": "d468fb2366677bf48fbbb7e223d84eb7efb0608cb68a6676b641459befb0027a",
    "players": "a0ad11b9f7bb8f845c6f62bc2cacc27639ea7a7f2f9ce861485297bc6db0d0c2",
}

WYSCOUT_FILES = {
    "eventid2name.csv": "https://ndownloader.figshare.com/files/21385245",
    "tags2name.csv": "https://ndownloader.figshare.com/files/21385239",
    "players.json": "https://ndownloader.figshare.com/files/15073721",
    "teams.json": "https://ndownloader.figshare.com/files/15073697",
    "competitions.json": "https://ndownloader.figshare.com/files/15073685",
    "matches.zip": "https://ndownloader.figshare.com/files/14464622",
    "events.zip": "https://ndownloader.figshare.com/files/14464685",
}

UNDERSTAT_FILES = [
    "epl_shot_data.rds",
    "la_liga_shot_data.rds",
    "bundesliga_shot_data.rds",
    "serie_a_shot_data.rds",
    "ligue_1_shot_data.rds",
]

BIG5_PREFIXES = ("ENG_M_1st", "ESP_M_1st", "GER_M_1st", "ITA_M_1st", "FRA_M_1st")

FOTMOB_IDS = ("42", "73", "50", "47", "87", "54", "55", "53")

STATSBOMB_360_COMP_SEASONS = [
    (55, 282),   # UEFA Euro 2024
    (55, 43),    # UEFA Euro 2020
    (43, 106),   # FIFA World Cup 2022
    (9, 281),    # 1. Bundesliga 2023/24 (Bayer Leverkusen)
    (11, 90),    # La Liga 2020/21
    (7, 108),    # Ligue 1 2021/22
    (7, 235),    # Ligue 1 2022/23
]

STATSBOMB_NON360_CORE_COMP_SEASONS = [
    (43, 3),     # FIFA World Cup 2018
    (223, 282),  # Copa America 2024
]

STATSBOMB_1516_COMP_SEASONS = [
    (2, 27),     # Premier League 2015/16
    (11, 27),    # La Liga 2015/16
    (12, 27),    # Serie A 2015/16
    (7, 27),     # Ligue 1 2015/16
    (9, 27),     # 1. Bundesliga 2015/16 (34 matches)
]

_thread_local = threading.local()


def get_session() -> requests.Session:
    """Return a thread-local requests.Session configured with browser headers."""
    sess = getattr(_thread_local, "session", None)
    if sess is None:
        sess = requests.Session()
        sess.headers.update({"User-Agent": USER_AGENT})
        _thread_local.session = sess
    return sess


def download_file(
    url: str,
    dest_path: Path,
    *,
    allow_404: bool = False,
    allow_403: bool = False,
    retries: int = 4,
    timeout: int = 120,
) -> str:
    """Download URL to dest_path atomically with resume-skip and retries.

    Returns one of: 'skipped', 'downloaded', 'missing_404', 'blocked_403', 'error'.
    """
    if dest_path.exists() and dest_path.stat().st_size > 0:
        return "skipped"

    dest_path.parent.mkdir(parents=True, exist_ok=True)
    part_path = dest_path.with_name(dest_path.name + ".part")

    for attempt in range(1, retries + 1):
        try:
            sess = get_session()
            with sess.get(url, stream=True, timeout=timeout) as resp:
                if resp.status_code == 404 and allow_404:
                    return "missing_404"
                if resp.status_code == 403 and allow_403:
                    return "blocked_403"
                if resp.status_code in (429, 500, 502, 503, 504):
                    raise requests.HTTPError(f"HTTP {resp.status_code}", response=resp)
                resp.raise_for_status()

                content_encoding = (resp.headers.get("Content-Encoding") or "").strip().lower()
                expected_len_hdr = resp.headers.get("Content-Length")
                expected_len = (
                    int(expected_len_hdr)
                    if expected_len_hdr and expected_len_hdr.isdigit() and content_encoding in ("", "identity")
                    else None
                )

                bytes_written = 0
                with open(part_path, "wb") as f:
                    for chunk in resp.iter_content(chunk_size=1024 * 256):
                        if chunk:
                            f.write(chunk)
                            bytes_written += len(chunk)

                if bytes_written == 0:
                    raise IOError("Downloaded 0 bytes")
                if expected_len is not None and bytes_written != expected_len:
                    raise IOError(f"Incomplete download: {bytes_written} != {expected_len}")

                os.replace(part_path, dest_path)
                return "downloaded"
        except Exception as exc:
            if part_path.exists():
                try:
                    part_path.unlink()
                except OSError:
                    pass
            if attempt < retries:
                time.sleep(min(2 ** attempt, 12))
            else:
                print(f"[ERROR] {url} -> {dest_path}: {exc}")
                return "error"
    return "error"


def get_release_asset_urls(tag: str) -> dict[str, str]:
    """Fetch {filename: download_url} from GitHub expanded_assets HTML (no API quota used)."""
    url = f"{WORLDFOOTBALLR_RELEASE_BASE}/expanded_assets/{tag}"
    sess = get_session()
    resp = sess.get(url, timeout=30)
    resp.raise_for_status()
    pattern = rf'href="(/JaseZiv/worldfootballR_data/releases/download/{re.escape(tag)}/([^"]+))"'
    assets: dict[str, str] = {}
    for rel_path, fname in re.findall(pattern, resp.text):
        assets[fname] = f"https://github.com{rel_path}"
    if not assets:
        raise RuntimeError(f"No assets found on expanded_assets page for tag={tag}")
    return assets


def dir_size_mb(path: Path) -> float:
    """Return total size in MB of all non-.part files under path."""
    if not path.exists():
        return 0.0
    total_bytes = sum(
        p.stat().st_size for p in path.rglob("*") if p.is_file() and not p.name.endswith(".part")
    )
    return total_bytes / (1024 * 1024)


def download_asset_list(
    urls: list[tuple[str, Path]],
    label: str,
    max_workers: int = 6,
    *,
    allow_403: bool = False,
) -> dict[str, int]:
    """Download a list of (url, dest_path) pairs with bounded concurrency."""
    counts = {"downloaded": 0, "skipped": 0, "missing_404": 0, "blocked_403": 0, "error": 0}
    total = len(urls)
    if total == 0:
        print(f"[{label}] Nothing to download.")
        return counts

    t0 = time.perf_counter()
    print(f"[{label}] Starting ({total} files, workers={max_workers})...")
    with ThreadPoolExecutor(max_workers=max_workers) as pool:
        futures = {
            pool.submit(download_file, url, path, allow_403=allow_403): (url, path)
            for url, path in urls
        }
        done = 0
        for fut in as_completed(futures):
            status = fut.result()
            counts[status] += 1
            done += 1
            if done % 20 == 0 or done == total:
                elapsed = time.perf_counter() - t0
                print(
                    f"  [{label}] {done}/{total} ({elapsed:.1f}s) | "
                    f"new={counts['downloaded']} skip={counts['skipped']} "
                    f"403={counts['blocked_403']} err={counts['error']}"
                )
    return counts


def download_understat_shots(data_dir: Path) -> dict[str, int]:
    """Download Big 5 Understat shot-level .rds files."""
    out_dir = data_dir / "understat_shots"
    assets = get_release_asset_urls("understat_shots")
    jobs = [(assets[f], out_dir / f) for f in UNDERSTAT_FILES if f in assets]
    return download_asset_list(jobs, "understat_shots", max_workers=6)


def download_fbref_big5_season(data_dir: Path) -> dict[str, int]:
    """Download all 21 FBref Big 5 season-level .rds tables."""
    out_dir = data_dir / "fbref_big5_season"
    assets = get_release_asset_urls("fb_big5_advanced_season_stats")
    jobs = [(url, out_dir / fname) for fname, url in sorted(assets.items()) if fname.endswith(".rds")]
    return download_asset_list(jobs, "fbref_big5_season", max_workers=6)


def download_fbref_match_shooting(data_dir: Path) -> dict[str, int]:
    """Download Big 5 match-level shooting .csv files."""
    out_dir = data_dir / "fbref_match_shooting"
    assets = get_release_asset_urls("fb_match_shooting")
    jobs = [
        (assets[f"{p}_match_shooting.csv"], out_dir / f"{p}_match_shooting.csv")
        for p in BIG5_PREFIXES
        if f"{p}_match_shooting.csv" in assets
    ]
    return download_asset_list(jobs, "fbref_match_shooting", max_workers=6)


def download_fbref_match_summary(data_dir: Path, include_full_match: bool = False) -> dict[str, int]:
    """Download Big 5 match-level summary (and optionally possession/misc) .csv files."""
    assets = get_release_asset_urls("fb_advanced_match_stats")
    out_dir = data_dir / "fbref_match_summary"
    jobs: list[tuple[str, Path]] = []
    for p in BIG5_PREFIXES:
        for role in ("player", "team"):
            fname = f"{p}_summary_{role}_advanced_match_stats.csv"
            if fname in assets:
                jobs.append((assets[fname], out_dir / fname))
    counts = download_asset_list(jobs, "fbref_match_summary", max_workers=6)

    if include_full_match:
        full_dir = data_dir / "fbref_match_full"
        extra_jobs: list[tuple[str, Path]] = []
        for p in BIG5_PREFIXES:
            for stat in ("possession", "misc"):
                for role in ("player", "team"):
                    fname = f"{p}_{stat}_{role}_advanced_match_stats.csv"
                    if fname in assets:
                        extra_jobs.append((assets[fname], full_dir / fname))
        extra_counts = download_asset_list(extra_jobs, "fbref_match_full", max_workers=6)
        for k, v in extra_counts.items():
            counts[k] += v
    return counts


def download_fotmob_match_details(data_dir: Path) -> dict[str, int]:
    """Download selected FotMob league/cup match_details .rds files."""
    out_dir = data_dir / "fotmob_match_details"
    assets = get_release_asset_urls("fotmob_match_details")
    jobs = [
        (assets[f"{lid}_match_details.rds"], out_dir / f"{lid}_match_details.rds")
        for lid in FOTMOB_IDS
        if f"{lid}_match_details.rds" in assets
    ]
    return download_asset_list(jobs, "fotmob_match_details", max_workers=6)


def extract_zip_if_needed(zip_path: Path, target_dir: Path) -> None:
    """Extract zip_path into target_dir unless all expected files are already extracted."""
    target_dir.mkdir(parents=True, exist_ok=True)
    with zipfile.ZipFile(zip_path, "r") as zf:
        members = [m for m in zf.infolist() if not m.is_dir()]
        needs_extract = any(
            not (target_dir / m.filename).exists() or (target_dir / m.filename).stat().st_size != m.file_size
            for m in members
        )
        if needs_extract:
            print(f"  [wyscout_2017_18] Extracting {zip_path.name} ({len(members)} files) -> {target_dir}")
            zf.extractall(target_dir)
        else:
            print(f"  [wyscout_2017_18] Already extracted: {target_dir}")


def download_wyscout(data_dir: Path) -> dict[str, int]:
    """Extract local Wyscout archive if present, else try Figshare download and extract."""
    manual_dir = data_dir / "Wyscout_dataset"
    out_dir = manual_dir if (manual_dir / "events.zip").exists() else (data_dir / "wyscout_2017_18")
    if out_dir == manual_dir:
        print(f"  [wyscout_2017_18] Found existing archive in {manual_dir}, skipping Figshare download.")
        counts = {"downloaded": 0, "skipped": len(WYSCOUT_FILES), "missing_404": 0, "blocked_403": 0, "error": 0}
    else:
        jobs = [(url, out_dir / fname) for fname, url in WYSCOUT_FILES.items()]
        counts = download_asset_list(jobs, "wyscout_2017_18", max_workers=4, allow_403=True)
        if counts["blocked_403"] > 0 or counts["error"] > 0:
            print(
                "  [wyscout_2017_18] Figshare blocked automated requests. "
                "If desired, manually download from https://figshare.com/collections/Soccer_match_event_dataset/4415000 "
                f"into {out_dir} and re-run to auto-extract."
            )
    for zip_name, sub_dir in (("matches.zip", "matches"), ("events.zip", "events")):
        zp = out_dir / zip_name
        if zp.exists():
            extract_zip_if_needed(zp, out_dir / sub_dir)
    return counts


def download_skillcorner(data_dir: Path) -> dict[str, int]:
    """Download SkillCorner open data metadata, dynamic_events, phases_of_play, and match JSON."""
    out_dir = data_dir / "skillcorner"
    matches_path = out_dir / "matches.json"
    st = download_file(f"{SKILLCORNER_RAW_BASE}/matches.json", matches_path)
    counts = {
        "downloaded": int(st == "downloaded"),
        "skipped": int(st == "skipped"),
        "missing_404": 0,
        "blocked_403": 0,
        "error": int(st == "error"),
    }
    if st == "error":
        return counts

    matches = json.loads(matches_path.read_text(encoding="utf-8"))
    jobs: list[tuple[str, Path]] = []
    for m in matches:
        mid = m["id"]
        mdir = out_dir / "matches" / str(mid)
        for suffix in ("dynamic_events.csv", "phases_of_play.csv", "match.json"):
            fname = f"{mid}_{suffix}"
            jobs.append((f"{SKILLCORNER_RAW_BASE}/matches/{mid}/{fname}", mdir / fname))

    sub_counts = download_asset_list(jobs, "skillcorner", max_workers=8)
    for k, v in sub_counts.items():
        counts[k] += v
    return counts


def download_statsbomb(data_dir: Path, include_tier_a: bool, include_tier_b: bool, max_workers: int = 12) -> dict[str, int]:
    """Download StatsBomb Open Data competitions, match lists, events, lineups, and 360 frames."""
    sb_dir = data_dir / "statsbomb"
    counts = {"downloaded": 0, "skipped": 0, "missing_404": 0, "blocked_403": 0, "error": 0}

    comp_path = sb_dir / "competitions.json"
    st = download_file(f"{STATSBOMB_RAW_BASE}/competitions.json", comp_path)
    counts[st] += 1
    if st == "error":
        return counts

    competitions = json.loads(comp_path.read_text(encoding="utf-8"))
    ucl_comp_seasons = sorted(
        {
            (int(c["competition_id"]), int(c["season_id"]))
            for c in competitions
            if int(c["competition_id"]) == 16 and int(str(c["season_name"])[:4]) >= 1999
        }
    )

    selected_specs: list[tuple[int, int, bool]] = []
    if include_tier_a:
        for cid, sid in STATSBOMB_360_COMP_SEASONS:
            selected_specs.append((cid, sid, True))
        for cid, sid in STATSBOMB_NON360_CORE_COMP_SEASONS + ucl_comp_seasons:
            selected_specs.append((cid, sid, False))
    if include_tier_b:
        for cid, sid in STATSBOMB_1516_COMP_SEASONS:
            selected_specs.append((cid, sid, False))

    # Fetch matches/{cid}/{sid}.json and deduplicate match IDs
    match_tasks: dict[int, bool] = {}  # match_id -> needs_360
    for cid, sid, needs_360 in selected_specs:
        m_path = sb_dir / "matches" / str(cid) / f"{sid}.json"
        m_st = download_file(f"{STATSBOMB_RAW_BASE}/matches/{cid}/{sid}.json", m_path)
        counts[m_st] += 1
        if m_st == "error" or not m_path.exists():
            continue
        matches = json.loads(m_path.read_text(encoding="utf-8"))
        for m in matches:
            mid = int(m["match_id"])
            match_tasks[mid] = match_tasks.get(mid, False) or needs_360

    file_jobs: list[tuple[str, Path, bool]] = []  # (url, dest, allow_404)
    for mid, needs_360 in sorted(match_tasks.items()):
        file_jobs.append((f"{STATSBOMB_RAW_BASE}/events/{mid}.json", sb_dir / "events" / f"{mid}.json", False))
        file_jobs.append((f"{STATSBOMB_RAW_BASE}/lineups/{mid}.json", sb_dir / "lineups" / f"{mid}.json", False))
        if needs_360:
            file_jobs.append((f"{STATSBOMB_RAW_BASE}/three-sixty/{mid}.json", sb_dir / "three-sixty" / f"{mid}.json", True))

    label = "statsbomb_tier_" + ("A+B" if (include_tier_a and include_tier_b) else ("A" if include_tier_a else "B"))
    total = len(file_jobs)
    t_sb = time.perf_counter()
    print(f"[{label}] Downloading {total} files for {len(match_tasks)} unique matches (workers={max_workers})...")

    with ThreadPoolExecutor(max_workers=max_workers) as pool:
        futures = {
            pool.submit(download_file, url, path, allow_404=allow_404): path
            for url, path, allow_404 in file_jobs
        }
        done = 0
        for fut in as_completed(futures):
            status = fut.result()
            counts[status] += 1
            done += 1
            if done % 100 == 0 or done == total:
                elapsed = time.perf_counter() - t_sb
                print(
                    f"  [{label}] {done}/{total} ({elapsed:.1f}s) | "
                    f"new={counts['downloaded']} skip={counts['skipped']} "
                    f"404={counts['missing_404']} err={counts['error']}"
                )
    return counts



def download_11footy(data_dir: Path) -> dict[str, int]:
    dest = data_dir / "11footy"
    dest.mkdir(parents=True, exist_ok=True)
    counts = {"downloaded": 0, "skipped": 0, "extracted": 0, "error": 0}
    for stem, expected in ELEVENFOOTY_ASSETS.items():
        archive = dest / f"{stem}.db.xz"
        db = dest / f"{stem}.db"
        part = db.with_suffix(".db.part")
        try:
            status = download_file(ELEVENFOOTY_RELEASE + archive.name, archive)
            if status == "error":
                raise OSError(f"Download failed for {archive.name}")
            digest = sha256()
            with archive.open("rb") as packed:
                for chunk in iter(lambda: packed.read(1024 * 1024), b""):
                    digest.update(chunk)
            if digest.hexdigest() != expected:
                # Remove the invalid archive so the next run fetches it again.
                archive.unlink()
                raise ValueError(f"SHA-256 mismatch for {archive.name}")
            if not db.is_file() or not db.stat().st_size:
                with lzma.open(archive, "rb") as packed, part.open("wb") as out:
                    shutil.copyfileobj(packed, out, length=1024 * 1024)
                part.replace(db)
                counts["extracted"] += 1
            counts[status] += 1
            print(f"  [verified] {archive.name} -> {db.name}")
        except (OSError, ValueError, lzma.LZMAError) as error:
            part.unlink(missing_ok=True)
            print(f"  [ERROR] {stem}: {error}")
            counts["error"] += 1
    return counts


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description="Download public football analytics datasets.")
    parser.add_argument(
        "--tier",
        choices=("core", "statsbomb_1516", "11footy", "all"),
        default="core",
        help="core = datasets 1-7 + StatsBomb Tier A; statsbomb_1516 = StatsBomb 2015/16 Big 5; 11footy = pinned lineup archive; all = all three.",
    )
    parser.add_argument(
        "--include-fbref-full-match",
        action="store_true",
        help="Also download FBref match-level possession & misc CSV tables (~400 MB extra).",
    )
    parser.add_argument(
        "--workers",
        type=int,
        default=12,
        help="Concurrent worker threads for StatsBomb JSON downloads (default: 12).",
    )
    return parser.parse_args()


def run_step(name: str, folder: Path, fn) -> tuple[dict[str, int], float, float]:
    """Run a dataset download step and return (counts, elapsed_sec, folder_mb)."""
    t0 = time.perf_counter()
    counts = fn()
    dt = time.perf_counter() - t0
    mb = dir_size_mb(folder)
    print(f"  -> Finished {name} in {dt:.1f}s | dir size = {mb:.2f} MB\n")
    return counts, dt, mb


def main() -> int:
    args = parse_args()
    project_root = Path(__file__).resolve().parent.parent
    data_dir = project_root / "data"
    data_dir.mkdir(parents=True, exist_ok=True)

    summary: dict[str, tuple[dict[str, int], float, float]] = {}
    t_all = time.perf_counter()

    if args.tier in ("core", "all"):
        summary["skillcorner"] = run_step("skillcorner", data_dir / "skillcorner", lambda: download_skillcorner(data_dir))
        summary["wyscout_2017_18"] = run_step("wyscout_2017_18", data_dir / "wyscout_2017_18", lambda: download_wyscout(data_dir))
        summary["understat_shots"] = run_step("understat_shots", data_dir / "understat_shots", lambda: download_understat_shots(data_dir))
        summary["fbref_big5_season"] = run_step("fbref_big5_season", data_dir / "fbref_big5_season", lambda: download_fbref_big5_season(data_dir))
        summary["fbref_match_shooting"] = run_step("fbref_match_shooting", data_dir / "fbref_match_shooting", lambda: download_fbref_match_shooting(data_dir))
        summary["fbref_match_summary"] = run_step(
            "fbref_match_summary",
            data_dir / "fbref_match_summary",
            lambda: download_fbref_match_summary(data_dir, include_full_match=args.include_fbref_full_match),
        )
        summary["fotmob_match_details"] = run_step("fotmob_match_details", data_dir / "fotmob_match_details", lambda: download_fotmob_match_details(data_dir))
        summary["statsbomb_tier_a"] = run_step(
            "statsbomb_tier_a",
            data_dir / "statsbomb",
            lambda: download_statsbomb(
                data_dir,
                include_tier_a=True,
                include_tier_b=(args.tier == "all"),
                max_workers=args.workers,
            ),
        )
    elif args.tier == "statsbomb_1516":
        summary["statsbomb_tier_b"] = run_step(
            "statsbomb_tier_b",
            data_dir / "statsbomb",
            lambda: download_statsbomb(
                data_dir,
                include_tier_a=False,
                include_tier_b=True,
                max_workers=args.workers,
            ),
        )

    if args.tier in ("11footy", "all"):
        summary["11footy"] = run_step("11footy", data_dir / "11footy", lambda: download_11footy(data_dir))

    print("\n=== DOWNLOAD SUMMARY ===")
    total_errors = 0
    for name, (c, dt, mb) in summary.items():
        total_errors += c.get("error", 0)
        print(f"  {name:22s}: {dt:6.1f}s | {mb:8.2f} MB | {c}")
    print(f"Total elapsed: {time.perf_counter() - t_all:.1f}s | Total data dir: {dir_size_mb(data_dir):.2f} MB")
    return 1 if total_errors > 0 else 0


if __name__ == "__main__":
    raise SystemExit(main())
