"""EXAMPLE ONLY: how a report script saves into the app's folders.

Replace the dummy figures with the real report code. Needs matplotlib.
Run from anywhere: python python/example_usage.py
"""
import sys
import tempfile
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt  # noqa: E402
from matplotlib.backends.backend_pdf import PdfPages  # noqa: E402

sys.path.insert(0, str(Path(__file__).resolve().parent))
from report_paths import (add_scouting_report, box_score_path,  # noqa: E402
                          pitcher_report_path)

# The opponent can be its team_id from data/teams.csv ("OPPONE") or its name exactly as
# in schedule.csv ("OPP_ONE"). Both point at the same game folder.
DATE, OPP = "2027-06-04", "OPPONE"


def one_page_pdf(path, title):
    with PdfPages(path) as pdf:
        fig, ax = plt.subplots(figsize=(8.5, 11))
        ax.axis("off")
        ax.text(0.5, 0.9, title, ha="center", fontsize=22, weight="bold")
        ax.text(0.5, 0.85, "Example report from python/example_usage.py", ha="center")
        pdf.savefig(fig)
        plt.close(fig)
    print("Saved", path)


# 1. Team-wide pitcher report (goes to coaches/, staff only)
one_page_pdf(pitcher_report_path(DATE, OPP), "Pitcher report (staff)")

# 2. One player's own pitcher report (goes to players/eli_carver/)
one_page_pdf(pitcher_report_path(DATE, OPP, player="Eli Carver"), "Eli Carver pitcher report")

# 3. Box score (game root, whole team sees it)
one_page_pdf(box_score_path(DATE, OPP), "Box score")

# 4. A scouting library item
with tempfile.TemporaryDirectory() as tmp:
    src = Path(tmp) / "opp_two_advance.pdf"
    one_page_pdf(src, "OPP_TWO advance report")
    saved = add_scouting_report(src, title="OPP_TWO advance report (example)",
                                category="Advance scouting", opponent="OPP_TWO",
                                date="2027-06-05", visibility="Team",
                                notes="Made by python/example_usage.py")
    print("Added to library:", saved)
