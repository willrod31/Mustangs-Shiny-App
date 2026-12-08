"""Checks that the Python helpers match the R app. Run from anywhere: python python/test_report_paths.py"""
import json
import subprocess
import sys
import tempfile
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import report_paths as rp  # noqa: E402


def r_eval(expr):
    code = ('for (f in list.files("R", full.names = TRUE, pattern = "\\\\.R$")) source(f); '
            f'cat(paste({expr}, collapse = "\\n"))')
    out = subprocess.run(["Rscript", "-e", code], cwd=rp.APP_DIR, capture_output=True,
                         text=True, check=True)
    return out.stdout.strip().split("\n")


def main():
    fails = 0

    # game_id: normal game, opponent with spaces and punctuation, doubleheader _G2
    r_ids = r_eval('make_game_ids(c("2027-06-04", "2027-06-10", "2027-06-12", "2027-06-12"), '
                   'c("OPP_ONE", "St. Mary\'s Blue Sox", "Wilson", "Wilson"))')
    py_ids = [rp.game_id("2027-06-04", "OPP_ONE"),
              rp.game_id("2027-06-10", "St. Mary's Blue Sox"),
              rp.game_id("2027-06-12", "Wilson"),
              rp.game_id("2027-06-12", "Wilson", 2)]
    for r, p in zip(r_ids, py_ids):
        ok = r == p
        fails += not ok
        print(("PASS" if ok else "FAIL"), "game_id", repr(p), "R:", repr(r))

    names = ["Hollis, Jace", "O'Neil Jr., T.J.", " Smith  John "]
    r_slugs = r_eval("player_slug(c(" + ", ".join(json.dumps(n) for n in names) + "))")
    for n, r in zip(names, r_slugs):
        p = rp.player_slug(n)
        ok = r == p
        fails += not ok
        print(("PASS" if ok else "FAIL"), "player_slug", repr(n), "->", repr(p), "R:", repr(r))

    r_cats = r_eval("REPORT_CATEGORIES")
    ok = r_cats == rp.REPORT_CATEGORIES
    fails += not ok
    print(("PASS" if ok else "FAIL"), "REPORT_CATEGORIES match R/config.R")

    for name in ["box_score_hitters.pdf", "ump_notes.pdf", "pitcher_report.pdf", "batting.pdf", "x.pdf"]:
        r = r_eval(f'classify_report("{name}")')[0]
        ok = r == rp.classify_report(name)
        fails += not ok
        print(("PASS" if ok else "FAIL"), "classify_report", name, "->", r)

    # team_id -> short_name, using a throwaway teams file (the real one is not touched)
    with tempfile.TemporaryDirectory() as tmp:
        tf = Path(tmp) / "teams.csv"
        tf.write_text("team_id,name,short_name,trackman_codes,division,is_us\n"
                      "MAR,Martinsville Mustangs,Martinsville,MAR_MUS,,TRUE\n"
                      "OAK,Oakdale Owls,Oakdale,OAK_OWL,,FALSE\n", encoding="utf-8")
        cases = [("OAK", "Oakdale"), ("oak", "Oakdale"), ("Oakdale", "Oakdale"), ("St. Mary's", "St. Mary's")]
        for given, want in cases:
            got = rp.opponent_name(given, tf)
            ok = got == want
            fails += not ok
            print(("PASS" if ok else "FAIL"), "opponent_name", repr(given), "->", repr(got))
        orig = rp.GAMES_DIR
        rp.GAMES_DIR = Path(tmp) / "games"
        try:
            folder = rp.game_folder("2027-06-06", "OAK", teams_file=tf)
        finally:
            rp.GAMES_DIR = orig
        ok = folder.name == "2027-06-06_Oakdale"
        fails += not ok
        print(("PASS" if ok else "FAIL"), "game_folder with team_id OAK ->", folder.name)

    print("\nAll tests passed." if fails == 0 else f"\n{fails} test(s) failed.")
    sys.exit(1 if fails else 0)


if __name__ == "__main__":
    main()
