"""Extract regular-season 11footy lineups and fixtures from SQLite to cache/."""

from collections import defaultdict
from contextlib import closing
import csv
from pathlib import Path
import sqlite3

ROOT = Path(__file__).resolve().parents[1]
LEAGUES = {
    "england.premier-league": "PL", "spain.la-liga": "LL",
    "italy.serie-a": "SA", "germany.bundesliga": "BL", "france.ligue-1": "L1",
}
ROLE_CODES = {
    "CF": "F CF CF-L CF-R ST F-C FW",
    "WF": "LF RF F-L F-R LW RW LWF RWF FWL FWR",
    "WAM": "AM-L AM-R AML AMR",
    "AM": "AM CAM SS RCF AMC",
    "WM": "LM RM ML MR",
    "CM_DM": "CM CM-L CM-R DM DMC M RCM MC DML DMR",
    "DEF": "CD CD-L CD-R LB RB SW D DC DL DR",
    "GK": "G GK",
}
ROLES = {code: role for role, codes in ROLE_CODES.items() for code in codes.split()}
REGULAR = "s.season BETWEEN 2014 AND 2023 AND m.stage IS NULL"
FIXTURE_FIELDS = (
    "league_code", "Season_End_Year", "match_id_11f", "local_date",
    "home_team_name", "away_team_name", "home_team_short", "away_team_short",
)
FIELDS = FIXTURE_FIELDS + (
    "team_name", "opp_team_name", "is_home", "player_id_11f", "player_name",
    "short_name", "birth_date", "started", "position_code",
    "minutes_played", "formation", "n_cf_xi",
    "goals_11f", "shots_11f", "is_2cf_xi", "starter_role",
)


def open_db(stem: str) -> sqlite3.Connection:
    path = ROOT / "data" / "11footy" / f"{stem}.db"
    return sqlite3.connect(path.as_uri() + "?mode=ro&immutable=1", uri=True)


def extract(appearances_path: Path, fixtures_path: Path) -> None:
    with closing(open_db("players")) as db:
        players = {pid: (name, short, birth) for pid, name, short, birth in
                   db.execute("SELECT player_id, name, short_name, birth_date FROM players")}

    with appearances_path.open("w", newline="", encoding="utf-8") as f_app, \
         fixtures_path.open("w", newline="", encoding="utf-8") as f_fix:
        w_app, w_fix = csv.writer(f_app), csv.writer(f_fix)
        w_app.writerow(FIELDS)
        w_fix.writerow(FIXTURE_FIELDS + ("home_goals", "away_goals"))

        for stem, league in LEAGUES.items():
            with closing(open_db(stem)) as db:
                matches = {}
                for mid, season, local, hid, aid, home, away, hs, aws, hg, ag in db.execute(f"""
                    SELECT m.match_id, s.season + 1, m.local_date, m.home_team_id,
                           m.away_team_id, h.name, a.name, h.short_name, a.short_name, m.home_goals, m.away_goals
                    FROM matches m JOIN seasons s USING (season_id)
                    JOIN teams h ON h.team_id = m.home_team_id
                    JOIN teams a ON a.team_id = m.away_team_id
                    WHERE {REGULAR}
                """):
                    matches[mid] = ((league, season, mid, local, home, away, hs, aws), hid, aid)
                    w_fix.writerow((*matches[mid][0], hg, ag))

                lineups = defaultdict(list)
                for rec in db.execute(f"""
                    SELECT mp.match_id, mp.team_id, mp.player_id, mp.started,
                           mp.position_code, mp.minutes_played, p.minutes_played,
                           ts.formation, p.goals, p.shots
                    FROM match_players mp JOIN matches m USING (match_id)
                    JOIN seasons s USING (season_id)
                    LEFT JOIN player_match_statistics p USING (match_id, team_id, player_id)
                    LEFT JOIN match_team_sheets ts USING (match_id, team_id)
                    WHERE {REGULAR}
                """):
                    lineups[rec[:2]].append(rec[2:])

                for (mid, tid), rows in lineups.items():
                    n_cf = sum(ROLES.get(r[2]) == "CF" for r in rows if r[1] == 1)
                    fixture, hid, _ = matches[mid]
                    home = int(tid == hid)
                    team, opp = (fixture[4], fixture[5]) if home else (fixture[5], fixture[4])
                    for pid, started, code, lineup_min, stat_min, form, goals, shots in rows:
                        minutes = lineup_min if lineup_min and lineup_min > 0 else stat_min
                        if minutes is None or not 1 <= minutes <= 90:
                            continue
                        name, short, birth = players.get(pid, (None, None, None))
                        role = ROLES.get(code) if started else None
                        w_app.writerow((
                            *fixture, team, opp, home, pid, name, short, birth, started,
                            code, minutes, form, n_cf, goals, shots, int(n_cf >= 2), role,
                        ))


if __name__ == "__main__":
    cache = ROOT / "cache"
    cache.mkdir(exist_ok=True)
    extract(cache / "11footy_player_matches_10yr.csv", cache / "11footy_fixtures_10yr.csv")
