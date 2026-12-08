"""Helpers so the Python report scripts save straight into the Shiny app's folders.

Standard library only. The Shiny app never runs Python; it only shows the files
these helpers put in place.

Where game files live (same rules as the app):
    reports/games/<game_id>/                  whole team (box scores)
    reports/games/<game_id>/coaches/          coaches and admin only
    reports/games/<game_id>/players/<slug>/   one player, plus coaches and admin
"""
import csv
import datetime
import re
import shutil
from pathlib import Path

APP_DIR = Path(__file__).resolve().parent.parent   # repo root = Shiny app folder
GAMES_DIR = APP_DIR / "reports" / "games"
REPORTS_DIR = APP_DIR / "reports" / "files"
REPORTS_IDX = APP_DIR / "reports" / "index.csv"
SCHEDULE_FILE = APP_DIR / "data" / "schedule.csv"
TEAMS_FILE = APP_DIR / "data" / "teams.csv"

# Must match REPORT_CATEGORIES in R/config.R (the test checks this).
REPORT_CATEGORIES = ["Advance scouting", "Opponent hitters", "Opponent pitchers",
                     "Postgame (written)", "Player development", "Other"]
INDEX_COLS = ["id", "title", "category", "opponent", "player", "date", "visibility",
              "file", "notes", "uploaded_by", "uploaded_at"]


def player_slug(name):
    """Must match player_slug() in R/schedule.R exactly. 'Hollis, Jace' -> 'hollis_jace'."""
    s = re.sub(r"[^a-z0-9]+", "_", str(name).strip().lower())
    return s.strip("_")


def game_id(date, opponent, game_num=1):
    """Must match make_game_ids() in R/schedule.R exactly."""
    gid = f"{date}_{re.sub(r'[^A-Za-z0-9]+', '', opponent)}"
    return gid + (f"_G{game_num}" if game_num > 1 else "")


def classify_report(name):
    """Same order as the app: box, ump, pitch, hit|bat, else Other."""
    n = Path(name).name.lower()
    if "box" in n:
        return "Box score"
    if "ump" in n:
        return "Umpire report"
    if "pitch" in n:
        return "Pitcher report"
    if re.search("hit|bat", n):
        return "Hitter report"
    return "Other"


def _parse_date(text):
    text = (text or "").strip()
    for fmt in ("%Y-%m-%d", "%m/%d/%Y", "%m/%d/%y"):
        try:
            return datetime.datetime.strptime(text, fmt).date()
        except ValueError:
            pass
    return None


def opponent_name(opponent, teams_file=None):
    """A team_id from data/teams.csv ('OAK') becomes that team's short_name ('Oakdale'),
    which is what the schedule uses. Anything else is returned unchanged."""
    path = Path(teams_file) if teams_file else TEAMS_FILE
    key = str(opponent).strip()
    if not path.exists():
        return key
    with open(path, newline="", encoding="utf-8") as fh:
        for r in csv.DictReader(fh):
            if (r.get("team_id") or "").strip().upper() == key.upper():
                return (r.get("short_name") or "").strip() or (r.get("name") or "").strip() or key
    return key


def schedule_ids():
    """Every game_id in data/schedule.csv, using the same rule as the app."""
    if not SCHEDULE_FILE.exists():
        return set()
    with open(SCHEDULE_FILE, newline="", encoding="utf-8") as fh:
        rows = [r for r in csv.DictReader(fh) if _parse_date(r.get("date"))]
    rows.sort(key=lambda r: _parse_date(r["date"]))   # stable, like the app
    ids, seen = set(), {}
    for r in rows:
        d = _parse_date(r["date"]).isoformat()
        seen[d] = seen.get(d, 0) + 1
        given = (r.get("game_id") or "").strip()
        ids.add(given or game_id(d, r.get("opponent", ""), seen[d]))
    return ids


def game_folder(date, opponent, game_num=1, coaches_only=False, player=None, teams_file=None):
    """opponent may be the schedule name ('Oakdale') or a team_id from data/teams.csv ('OAK')."""
    gid = game_id(date, opponent_name(opponent, teams_file), game_num)
    if gid not in schedule_ids():
        print(f"WARNING: {gid} is not in data/schedule.csv. Check the opponent spelling "
              f"and date match the schedule. Creating the folder anyway.")
    folder = GAMES_DIR / gid
    if player:
        folder = folder / "players" / player_slug(player)
    elif coaches_only:
        folder = folder / "coaches"
    folder.mkdir(parents=True, exist_ok=True)
    return folder


def _clear_type(folder, report_type):
    if not folder.is_dir():
        return
    for f in folder.iterdir():
        if f.is_file() and not f.name.startswith(".") and classify_report(f.name) == report_type:
            f.unlink()


def _report_path(stem, report_type, date, opponent, game_num, ext, player, team_dir):
    """One report per type per audience: delete the old one, whatever its extension."""
    opponent = opponent_name(opponent)
    if player:
        folder = game_folder(date, opponent, game_num, player=player)
        _clear_type(folder, report_type)
    else:
        folder = game_folder(date, opponent, game_num, coaches_only=(team_dir == "coaches"))
        root = GAMES_DIR / game_id(date, opponent, game_num)
        _clear_type(root, report_type)
        _clear_type(root / "coaches", report_type)
    return folder / f"{stem}.{ext.lstrip('.')}"


def box_score_path(date, opponent, game_num=1, ext="pdf"):
    """Box score at the game root: the whole team sees it."""
    return _report_path("box_score", "Box score", date, opponent, game_num, ext, None, "root")


def pitcher_report_path(date, opponent, game_num=1, ext="pdf", player=None):
    """player=None: staff report in coaches/. player='Hollis, Jace': that player's folder."""
    return _report_path("pitcher_report", "Pitcher report", date, opponent, game_num, ext,
                        player, "coaches")


def hitter_report_path(date, opponent, game_num=1, ext="pdf", player=None):
    return _report_path("hitter_report", "Hitter report", date, opponent, game_num, ext,
                        player, "coaches")


def umpire_report_path(date, opponent, game_num=1, ext="pdf", player=None):
    return _report_path("umpire_report", "Umpire report", date, opponent, game_num, ext,
                        player, "coaches")


def sanitize_name(name):
    """Same as sanitize_name() in R/data.R."""
    s = re.sub(r"[^A-Za-z0-9._-]+", "_", Path(name).name)
    s = re.sub(r"_+", "_", s)
    s = re.sub(r"^[_.]+", "", s)
    return s or "file"


def add_scouting_report(src_file, title, category, opponent="", player="",
                        date="", visibility="Team", notes=""):
    """Copy a finished scouting report into the library and add its index row.

    Naming a player makes a Team report visible only to that player and the staff.
    """
    if category not in REPORT_CATEGORIES:
        raise ValueError(f"category must be one of {REPORT_CATEGORIES}, got {category!r}")
    if visibility not in ("Team", "Coaches"):
        raise ValueError(f"visibility must be 'Team' or 'Coaches', got {visibility!r}")
    src = Path(src_file)
    if not src.is_file():
        raise FileNotFoundError(src)
    now = datetime.datetime.now()
    rid = now.strftime("%Y%m%d%H%M%S") + f"{now.microsecond // 1000:03d}"
    fname = f"{rid}_{sanitize_name(src.name)}"
    REPORTS_DIR.mkdir(parents=True, exist_ok=True)
    shutil.copyfile(src, REPORTS_DIR / fname)
    row = {"id": rid, "title": title, "category": category, "opponent": opponent,
           "player": player, "date": str(date), "visibility": visibility, "file": fname,
           "notes": notes, "uploaded_by": "python",
           "uploaded_at": now.strftime("%Y-%m-%d %H:%M:%S")}
    new_file = not REPORTS_IDX.exists() or REPORTS_IDX.stat().st_size == 0
    with open(REPORTS_IDX, "a", newline="", encoding="utf-8") as fh:
        w = csv.DictWriter(fh, fieldnames=INDEX_COLS)
        if new_file:
            w.writeheader()
        w.writerow(row)
    return REPORTS_DIR / fname
