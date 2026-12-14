"""Resumable downloader for the public football datasets used in this project.

Usage:
    python scripts/download_datasets.py --tier all
    python scripts/download_datasets.py --tier core
    python scripts/download_datasets.py --tier 11footy
    python scripts/download_datasets.py --tier statsbomb_1516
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

import requests

USER_AGENT = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36"
WF_RELEASE_BASE = "https://github.com/JaseZiv/worldfootballR_data/releases"
STATSBOMB_RAW = "https://raw.githubusercontent.com/hudl/open-data/master/data"
ELEVENFOOTY_BASE = (
    "https://github.com/fm-devlab/11footy-dataset/releases/download/11footy-2026-11-10/"
)

UNDERSTAT_FILES = (
    "epl_shot_data.rds", "la_liga_shot_data.rds", "bundesliga_shot_data.rds",
    "serie_a_shot_data.rds", "ligue_1_shot_data.rds",
)
BIG5_PREFIXES = ("ENG_M_1st", "ESP_M_1st", "GER_M_1st", "ITA_M_1st", "FRA_M_1st")
FOTMOB_IDS = ("42", "73")  # UCL and UEL
STATSBOMB_1516 = ((2, 27), (11, 27), (12, 27), (7, 27))  # 4 complete 2015/16 leagues
ELEVENFOOTY_ASSETS = {
    "england.premier-league": "a74e735c01a0f6da9b871ade0031573e212ba7f8be0698b29d240921aea0485f",
    "spain.la-liga": "37337e1195a178c6732775551eefa9ef9f875ceb7fd8fa91ac31174655501d49",
    "italy.serie-a": "bf9179e4ecb44afeea7c434c938730cf5aa714d17286996bafb4ddbe2fcfb09a",
    "germany.bundesliga": "0ad4307cf2e143ac47347fd3544f6b1384d7db78f4ad725828b6e4e4c7f037f0",
    "france.ligue-1": "d468fb2366677bf48fbbb7e223d84eb7efb0608cb68a6676b641459befb0027a",
    "players": "a0ad11b9f7bb8f845c6f62bc2cacc27639ea7a7f2f9ce861485297bc6db0d0c2",
}

_local = threading.local()


def session() -> requests.Session:
    if not hasattr(_local, "s"):
        _local.s = requests.Session()
        _local.s.headers["User-Agent"] = USER_AGENT
    return _local.s


def fetch(url: str, dest: Path, retries: int = 3, timeout: int = 120) -> str:
    if dest.exists() and dest.stat().st_size > 0:
        return "skipped"
    dest.parent.mkdir(parents=True, exist_ok=True)
    part = dest.with_name(dest.name + ".part")
    for attempt in range(1, retries + 1):
        try:
            with session().get(url, stream=True, timeout=timeout) as r:
                r.raise_for_status()
                with part.open("wb") as f:
                    for chunk in r.iter_content(chunk_size=262_144):
                        if chunk:
                            f.write(chunk)
            os.replace(part, dest)
            return "downloaded"
        except Exception as exc:
            part.unlink(missing_ok=True)
            if attempt < retries:
                time.sleep(2 * attempt)
            else:
                print(f"[ERROR] {url} -> {dest}: {exc}")
                return "error"
    return "error"


def release_assets(tag: str) -> dict[str, str]:
    resp = session().get(f"{WF_RELEASE_BASE}/expanded_assets/{tag}", timeout=30)
    resp.raise_for_status()
    pat = rf'href="(/JaseZiv/worldfootballR_data/releases/download/{re.escape(tag)}/([^"]+))"'
    return {name: f"https://github.com{path}" for path, name in re.findall(pat, resp.text)}


def fetch_batch(jobs: list[tuple[str, Path]], label: str, workers: int = 6) -> int:
    counts = {"downloaded": 0, "skipped": 0, "error": 0}
    with ThreadPoolExecutor(max_workers=workers) as pool:
        futs = [pool.submit(fetch, url, dst) for url, dst in jobs]
        for i, fut in enumerate(as_completed(futs), 1):
            counts[fut.result()] += 1
            if i % 100 == 0 or i == len(futs):
                print(f"  [{label}] {i}/{len(futs)} {counts}")
    return counts["error"]


def download_core(data_dir: Path) -> int:
    errors = 0
    us = release_assets("understat_shots")
    errors += fetch_batch([(us[f], data_dir / "understat_shots" / f) for f in UNDERSTAT_FILES if f in us], "understat")

    fb = release_assets("fb_big5_advanced_season_stats")
    errors += fetch_batch([(u, data_dir / "fbref_big5_season" / f) for f, u in sorted(fb.items()) if f.endswith(".rds")], "fbref_season")

    sh = release_assets("fb_match_shooting")
    errors += fetch_batch([(sh[f"{p}_match_shooting.csv"], data_dir / "fbref_match_shooting" / f"{p}_match_shooting.csv")
                           for p in BIG5_PREFIXES if f"{p}_match_shooting.csv" in sh], "fbref_shots")

    fm = release_assets("fotmob_match_details")
    errors += fetch_batch([(fm[f"{i}_match_details.rds"], data_dir / "fotmob_match_details" / f"{i}_match_details.rds")
                           for i in FOTMOB_IDS if f"{i}_match_details.rds" in fm], "fotmob")
    return errors


def download_11footy(data_dir: Path) -> int:
    dest = data_dir / "11footy"
    dest.mkdir(parents=True, exist_ok=True)
    errors = 0
    for stem, expected_sha in ELEVENFOOTY_ASSETS.items():
        xz, db = dest / f"{stem}.db.xz", dest / f"{stem}.db"
        if fetch(ELEVENFOOTY_BASE + xz.name, xz) == "error":
            errors += 1
            continue
        if sha256(xz.read_bytes()).hexdigest() != expected_sha:
            xz.unlink(missing_ok=True)
            print(f"[ERROR] SHA-256 mismatch for {xz.name}")
            errors += 1
            continue
        if not db.exists() or db.stat().st_size == 0:
            part = db.with_suffix(".db.part")
            with lzma.open(xz, "rb") as src, part.open("wb") as out:
                shutil.copyfileobj(src, out, length=1_048_576)
            part.replace(db)
        print(f"  [11footy] ready: {db.name}")
    return errors


def download_statsbomb_1516(data_dir: Path, workers: int = 12) -> int:
    sb = data_dir / "statsbomb"
    errors = int(fetch(f"{STATSBOMB_RAW}/competitions.json", sb / "competitions.json") == "error")
    match_ids: set[int] = set()
    for cid, sid in STATSBOMB_1516:
        m_path = sb / "matches" / str(cid) / f"{sid}.json"
        if fetch(f"{STATSBOMB_RAW}/matches/{cid}/{sid}.json", m_path) == "error":
            errors += 1
            continue
        for m in json.loads(m_path.read_text(encoding="utf-8")):
            match_ids.add(int(m["match_id"]))
    jobs = []
    for mid in sorted(match_ids):
        jobs.append((f"{STATSBOMB_RAW}/events/{mid}.json", sb / "events" / f"{mid}.json"))
        jobs.append((f"{STATSBOMB_RAW}/lineups/{mid}.json", sb / "lineups" / f"{mid}.json"))
    return errors + fetch_batch(jobs, "statsbomb_1516", workers=workers)


def main() -> int:
    ap = argparse.ArgumentParser(description="Download public football datasets for this project.")
    ap.add_argument("--tier", choices=("core", "11footy", "statsbomb_1516", "all"), default="all")
    ap.add_argument("--workers", type=int, default=12)
    args = ap.parse_args()

    data_dir = Path(__file__).resolve().parents[1] / "data"
    errors = 0
    if args.tier in ("core", "all"):
        errors += download_core(data_dir)
    if args.tier in ("11footy", "all"):
        errors += download_11footy(data_dir)
    if args.tier in ("statsbomb_1516", "all"):
        errors += download_statsbomb_1516(data_dir, workers=args.workers)
    return 1 if errors else 0


if __name__ == "__main__":
    raise SystemExit(main())
