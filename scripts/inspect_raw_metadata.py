"""Pure metadata & schema inspection for CSV and JSON football datasets.

No statistical modeling, player rankings, or analysis results are produced here.
"""

from __future__ import annotations

import csv
import json
from pathlib import Path


def dir_stats(path: Path) -> tuple[int, float]:
    if not path.exists():
        return 0, 0.0
    files = [p for p in path.rglob("*") if p.is_file() and not p.name.endswith(".part")]
    mb = sum(p.stat().st_size for p in files) / (1024 * 1024)
    return len(files), mb


def check_part_files(data_dir: Path) -> list[str]:
    return [str(p) for p in data_dir.rglob("*.part") if p.is_file()]


def inspect_csv_folder(folder: Path, season_cols: tuple[str, ...]) -> None:
    print(f"\n=== CSV DIR: {folder} ===")
    if not folder.exists():
        print("  [NOT FOUND]")
        return
    files = sorted(folder.glob("*.csv"))
    print(f"  CSV count: {len(files)}, Total MB: {sum(f.stat().st_size for f in files)/1024/1024:.2f}")
    for f in files:
        seasons = set()
        rows = 0
        with open(f, "r", encoding="utf-8", errors="replace", newline="") as fh:
            reader = csv.DictReader(fh)
            cols = reader.fieldnames or []
            active_scols = [c for c in season_cols if c in cols]
            for row in reader:
                rows += 1
                for c in active_scols:
                    if row.get(c):
                        seasons.add((c, row[c]))
        mb = f.stat().st_size / (1024 * 1024)
        s_summary = {}
        for c, val in seasons:
            s_summary.setdefault(c, set()).add(val)
        s_str = "; ".join(f"{k}={sorted(v)}" for k, v in s_summary.items())
        print(f"  - {f.name:52s} | {mb:6.2f} MB | rows={rows:>7} | ncol={len(cols):>2} | {s_str}")
        if f == files[0]:
            print(f"    Sample columns ({len(cols)}): {cols}")


def inspect_skillcorner(sc_dir: Path) -> None:
    print(f"\n=== SKILLCORNER: {sc_dir} ===")
    if not sc_dir.exists():
        print("  [NOT FOUND]")
        return
    n_files, mb = dir_stats(sc_dir)
    print(f"  Files: {n_files}, Total MB: {mb:.2f}")
    m_path = sc_dir / "matches.json"
    if m_path.exists():
        matches = json.loads(m_path.read_text(encoding="utf-8"))
        print(f"  matches.json count: {len(matches)}")
        if matches:
            dates = sorted(m.get("date_time", "")[:10] for m in matches if m.get("date_time"))
            print(f"  Date range: {dates[0]} to {dates[-1]}")

    dyn_files = sorted(sc_dir.glob("matches/*/*_dynamic_events.csv"))
    phase_files = sorted(sc_dir.glob("matches/*/*_phases_of_play.csv"))
    match_json_files = sorted(sc_dir.glob("matches/*/*_match.json"))
    print(f"  dynamic_events.csv={len(dyn_files)}, phases_of_play.csv={len(phase_files)}, match.json={len(match_json_files)}")

    dyn_rows = 0
    dyn_cols: list[str] = []
    event_types: dict[str, int] = {}
    obr_subtypes: dict[str, int] = {}
    for df_path in dyn_files:
        with open(df_path, "r", encoding="utf-8", errors="replace", newline="") as fh:
            reader = csv.DictReader(fh)
            if not dyn_cols:
                dyn_cols = reader.fieldnames or []
            for row in reader:
                dyn_rows += 1
                et = row.get("event_type", "")
                event_types[et] = event_types.get(et, 0) + 1
                if et == "off_ball_run":
                    st = row.get("event_subtype", "")
                    obr_subtypes[st] = obr_subtypes.get(st, 0) + 1
    print(f"  Total dynamic_events rows: {dyn_rows}, ncol={len(dyn_cols)}")
    print(f"  dynamic_events columns ({len(dyn_cols)}): {dyn_cols}")
    print(f"  event_type counts: {event_types}")
    print(f"  off_ball_run event_subtype counts: {obr_subtypes}")

    phase_rows = 0
    phase_cols: list[str] = []
    for pf in phase_files:
        with open(pf, "r", encoding="utf-8", errors="replace", newline="") as fh:
            reader = csv.DictReader(fh)
            if not phase_cols:
                phase_cols = reader.fieldnames or []
            for _ in reader:
                phase_rows += 1
    print(f"  Total phases_of_play rows: {phase_rows}, columns ({len(phase_cols)}): {phase_cols}")


def inspect_statsbomb(sb_dir: Path) -> None:
    print(f"\n=== STATSBOMB: {sb_dir} ===")
    if not sb_dir.exists():
        print("  [NOT FOUND]")
        return
    n_files, mb = dir_stats(sb_dir)
    events_dir = sb_dir / "events"
    lineups_dir = sb_dir / "lineups"
    ts_dir = sb_dir / "three-sixty"
    ev_files = sorted(events_dir.glob("*.json")) if events_dir.exists() else []
    lu_files = sorted(lineups_dir.glob("*.json")) if lineups_dir.exists() else []
    ts_files = sorted(ts_dir.glob("*.json")) if ts_dir.exists() else []
    print(f"  Total files={n_files}, Total MB={mb:.2f}")
    print(f"  events={len(ev_files)}, lineups={len(lu_files)}, three-sixty={len(ts_files)}")

    comp_path = sb_dir / "competitions.json"
    comp_map = {}
    if comp_path.exists():
        for c in json.loads(comp_path.read_text(encoding="utf-8")):
            comp_map[(int(c["competition_id"]), int(c["season_id"]))] = (
                c["competition_name"],
                c["season_name"],
                bool(c.get("match_available_360")),
            )

    print("  Downloaded competition-seasons breakdown:")
    matches_root = sb_dir / "matches"
    if matches_root.exists():
        for mfile in sorted(matches_root.glob("*/*.json")):
            cid = int(mfile.parent.name)
            sid = int(mfile.stem)
            ms = json.loads(mfile.read_text(encoding="utf-8"))
            mids = [int(m["match_id"]) for m in ms]
            has_ev = sum((events_dir / f"{mid}.json").exists() for mid in mids)
            has_lu = sum((lineups_dir / f"{mid}.json").exists() for mid in mids)
            has_ts = sum((ts_dir / f"{mid}.json").exists() for mid in mids)
            cname, sname, has360_flag = comp_map.get((cid, sid), ("?", "?", False))
            print(
                f"    cid={cid:>3} sid={sid:>3} | {cname:22s} | {sname:10s} | "
                f"matches={len(mids):>3} | ev={has_ev:>3} lu={has_lu:>3} 360={has_ts:>3} (meta_360={has360_flag})"
            )

    # Check Bundesliga 2015/16 (9/27) team composition factually
    buli_1516 = matches_root / "9" / "27.json"
    if buli_1516.exists():
        ms = json.loads(buli_1516.read_text(encoding="utf-8"))
        teams = sorted({m["home_team"]["home_team_name"] for m in ms} | {m["away_team"]["away_team_name"] for m in ms})
        print(f"  Bundesliga 15/16 (9/27) matches={len(ms)}, unique teams={len(teams)}: {teams}")

    # Sample field/schema presence audit across a few downloaded event files
    sample_matches = []
    for cid, sid, lbl in [(55, 282, "Euro2024"), (2, 27, "EPL1516")]:
        mf = matches_root / str(cid) / f"{sid}.json"
        if mf.exists():
            ms = json.loads(mf.read_text(encoding="utf-8"))
            for m in ms[:3]:
                mid = int(m["match_id"])
                ep = events_dir / f"{mid}.json"
                if ep.exists():
                    sample_matches.append((lbl, mid, ep))

    for lbl, mid, ep in sample_matches[:4]:
        evs = json.loads(ep.read_text(encoding="utf-8"))
        top_keys = sorted({k for e in evs for k in e.keys()})
        types = sorted({e.get("type", {}).get("name") for e in evs if e.get("type")})
        shots = [e for e in evs if e.get("type", {}).get("name") == "Shot"]
        passes = [e for e in evs if e.get("type", {}).get("name") == "Pass"]
        pass_complete = [p for p in passes if "outcome" not in p.get("pass", {})]
        pass_incomplete = [p for p in passes if "outcome" in p.get("pass", {})]
        rec_comp = sum("recipient" in p.get("pass", {}) for p in pass_complete)
        rec_inc = sum("recipient" in p.get("pass", {}) for p in pass_incomplete)
        shot_keys = sorted({k for s in shots for k in s.get("shot", {}).keys()})
        pass_keys = sorted({k for p in passes for k in p.get("pass", {}).keys()})
        print(f"  Sample [{lbl} match={mid}] total_events={len(evs)}, types={types}")
        print(f"    top_keys={top_keys}")
        print(f"    shot_keys={shot_keys}")
        print(f"    pass_keys={pass_keys}")
        print(
            f"    pass.recipient presence: complete={rec_comp}/{len(pass_complete)}, "
            f"incomplete={rec_inc}/{len(pass_incomplete)}"
        )

    if ts_files:
        sample_ts = json.loads(ts_files[0].read_text(encoding="utf-8"))
        print(f"  Sample 360 file ({ts_files[0].name}): rows={len(sample_ts)}, keys={list(sample_ts[0].keys()) if sample_ts else []}")
        if sample_ts and sample_ts[0].get("freeze_frame"):
            print(f"    360 freeze_frame item keys: {list(sample_ts[0]['freeze_frame'][0].keys())}")


def inspect_wyscout(wy_dir: Path) -> None:
    print(f"\n=== WYSCOUT: {wy_dir} ===")
    if not wy_dir.exists():
        print("  [NOT FOUND]")
        return
    n_files, mb = dir_stats(wy_dir)
    print(f"  Files={n_files}, Total MB={mb:.2f}")
    for sub in ("matches", "events"):
        sd = wy_dir / sub
        if sd.exists():
            jfiles = sorted(sd.glob("*.json"))
            print(f"  {sub}/ json files ({len(jfiles)}): {[p.name for p in jfiles]}")
            for jf in jfiles:
                data = json.loads(jf.read_text(encoding="utf-8"))
                print(f"    - {jf.name}: count={len(data)}")
                if sub == "events" and jf == jfiles[0] and data:
                    print(f"      sample event keys: {list(data[0].keys())}")
                if sub == "matches" and jf == jfiles[0] and data:
                    print(f"      sample match keys: {list(data[0].keys())}")
    for jname in ("competitions.json", "teams.json", "players.json", "playerank.json"):
        jp = wy_dir / jname
        if jp.exists():
            obj = json.loads(jp.read_text(encoding="utf-8"))
            print(f"  {jname}: count={len(obj)}, sample_keys={list(obj[0].keys()) if isinstance(obj, list) and obj else type(obj).__name__}")
    for csv_name in ("eventid2name.csv", "tags2name.csv"):
        cp = wy_dir / csv_name
        if cp.exists():
            with open(cp, "r", encoding="utf-8", errors="replace") as fh:
                lines = fh.read().splitlines()
            print(f"  {csv_name}: lines={len(lines)}, preview={lines[:5]}")


def main() -> None:
    project_root = Path(__file__).resolve().parent.parent
    data_dir = project_root / "data"
    print(f"DATA ROOT: {data_dir}")
    n_all, mb_all = dir_stats(data_dir)
    print(f"TOTAL NON-PART FILES: {n_all}, TOTAL SIZE: {mb_all:.2f} MB ({mb_all/1024:.2f} GB)")
    parts = check_part_files(data_dir)
    print(f"LEFTOVER .part FILES: {len(parts)} {parts[:10]}")

    inspect_csv_folder(data_dir / "fbref_match_shooting", ("Season_End_Year", "Comp", "Country"))
    inspect_csv_folder(data_dir / "fbref_match_summary", ("Season_End_Year", "Comp", "Country"))
    if (data_dir / "fbref_match_full").exists():
        inspect_csv_folder(data_dir / "fbref_match_full", ("Season_End_Year", "Comp", "Country"))
    inspect_skillcorner(data_dir / "skillcorner")
    inspect_statsbomb(data_dir / "statsbomb")
    wy_dir = data_dir / "Wyscout_dataset" if (data_dir / "Wyscout_dataset").exists() else (data_dir / "wyscout_2017_18")
    inspect_wyscout(wy_dir)
    print("\n[RAW METADATA INSPECTION COMPLETE]")


if __name__ == "__main__":
    main()
