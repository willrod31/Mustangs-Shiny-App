# Mustangs Report Hub

A private website for the Martinsville Mustangs (summer collegiate baseball). Every
player and coach logs in to find the season schedule with each game's box score and
reports, season stats, TrackMan analysis, every team in the league and a scouting
library. It is built with R Shiny and works on phones.

## Tabs and who sees them

| Tab | What it does | Who sees it |
|---|---|---|
| Home | Welcome banner with Opening Day or the next game, the latest games (scores link to box scores) and the newest scouting reports | Everyone |
| Schedule | The season. Pick a game to open its page: the box score, then the official box score file and the pitcher, hitter and umpire reports, with download and preview | Everyone (players see only whole-team files and their own) |
| Stats | Season batting and pitching tables from the box scores, the team record, and a game log per player with links to each box score | Everyone when `PLAYERS_SEE_TEAM_STATS` is TRUE; otherwise a player sees only his own row |
| Teams | Every team in the league: roster, games against us, scouting reports and the pitchers we've seen. A League view shows the whole league schedule | Everyone |
| Analytics > Pitching | TrackMan pitching workspace (sub-tabs below) | Staff see everyone; a pitcher sees only himself |
| Analytics > Hitting | TrackMan hitting workspace (sub-tabs below) | Staff see everyone; a hitter sees only himself |
| Scouting library | Advance and opponent reports not tied to one game | Players see Team reports with no player named, or naming them |
| Add & manage | Box scores, game files, results, schedule, TrackMan files, library reports, season setup and logins | Coaches and admin (Logins, Logins from roster and Clear demo data: admin only) |
| Account | Who is signed in, and Sign out | Everyone |

### Pitching and Hitting

Both workspaces have a filter sidebar (date range, player, batter or pitcher hand, pitch
type and Reset filters) and sub-tabs. On a phone the sidebar starts closed and opens with
its toggle.

- **Pitching > Leaderboard:** Stuff (velo, spin, movement, extension per pitcher, or per
  pitch type once one pitcher is picked) or Results (IP, ERA, WHIP, K/9 and more, from
  the box scores, so the numbers match the Stats page).
- **Pitching > Pitch shape:** velo vs spin, release point, movement and locations.
- **Pitching > Heat maps:** a 5 x 5 location grid for pitches, Swing%, Whiff% or average EV.
- **Pitching > Trends:** game by game velo, spin, IVB, HB, extension or usage, one line
  per pitch type (pick a pitcher first).
- **Pitching > Game report:** one game's pitcher lines, pitch mix and charts. The
  Schedule game page's **Game report** button opens it with that game selected.
- **Pitching > Compare (staff):** two pitchers side by side.
- **Hitting > Leaderboard:** Batted ball (EV, LA, Hard%, sweet spot) or Results (AVG,
  OBP, SLG and more, from the box scores).
- **Hitting > Batted balls:** EV vs launch angle with the sweet-spot band (8 to 32 deg)
  and a spray chart.
- **Hitting > Heat maps:** the same 5 x 5 grid from the hitter's side.
- **Hitting > Swing decisions:** swing, chase and whiff rates per pitch type plus an All row.
- **Hitting > Game report:** one game's hitter lines and the pitches each hitter saw.

**The heat-map grid:** the plate is split into a 5 x 5 grid seen from the catcher. The
middle 3 x 3 (outlined) is the strike zone and the outer ring is the area just outside
it. Each cell shows its number; gray means fewer than 3 pitches landed there, too few to
trust.

Modeled on UCLA's Bruin Sports Analytics TrackMan dashboard, simplified:
<https://github.com/Bruin-Sports-Analytics/2026-TrackMan-pitch-plotter>

## Roles

| Role | Can do |
|---|---|
| admin (you: `willrod31`) | everything a coach can, plus manage logins, season setup imports and publish |
| coach | see everything; enter box scores; add, edit and delete reports, TrackMan files, results, schedule, teams and rosters |
| player | see team-wide files, his own reports and his own TrackMan data, plus Stats and box scores when `PLAYERS_SEE_TEAM_STATS` is TRUE |

The owner login `willrod31` is created automatically the first time the app starts
(only its password hash is stored). It can't be removed or changed by anyone else.
The owner can change his own password in **Add & manage > Logins**.

## Setup

```r
install.packages(c("shiny", "bslib", "dplyr", "ggplot2", "DT", "readr", "sodium", "rsconnect"))
```

Our TrackMan team codes come from the `trackman_codes` column of our row in
`data/teams.csv` (see Before the season). `TEAM_CODES` in `R/config.R` is only the
fallback when there's no teams file yet.

Other settings in `R/config.R`:

- `PLAYERS_SEE_TEAM_STATS <- TRUE` lets players see the whole Stats page and every box
  score. Set it to `FALSE` to show each player only his own row.
- `BRAND` holds the team colors (navy and silver). Every color in the app comes from it,
  except the pitch-type colors.

## Run the demo

```r
source("scripts/make_demo_data.R")   # or: Rscript scripts/make_demo_data.R
shiny::runApp()
```

Demo logins: `admin`/`admin123`, `coach`/`coach123`, `player`/`player123`
(Jace Hollis, a hitter) and `pitcher`/`pitcher123` (Eli Carver, a pitcher).

The demo has six teams (us plus `OPP_ONE` to `OPP_FIVE`) with rosters, a league
schedule, TrackMan files for the first two games, box scores for the first two games
(the third played game is left without one on purpose) and sample reports. Everything it
makes is listed in `data/demo_manifest.csv`, so Clear demo data removes exactly that.

## Before the season

Work down the checklist at the top of **Add & manage** (it ticks each step off as you go).
Every step lives in **Add & manage > Season setup**. Each import works the same way:
**Download template** gives a CSV with the right headers and one example row; upload your
file; any problems appear in a red list with row numbers and nothing is saved; otherwise
check the preview and press **Import**. Replace is the default for teams and the league
schedule, Append for rosters (so you can load one team at a time).

1. **Add teams** (Teams pill). Every team in the league, ours included, in `data/teams.csv`:

   | column | example | notes |
   |---|---|---|
   | team_id | `MAR` | short code, unique, letters and numbers only |
   | name | `Martinsville Mustangs` | full name |
   | short_name | `Martinsville` | what shows in the schedule ("vs Wilson") |
   | trackman_codes | `MAR_MUS` | how the team appears in TrackMan's PitcherTeam/BatterTeam. Several codes are allowed, separated by `;` |
   | division | `North` | optional |
   | is_us | `TRUE` | exactly one row is TRUE |

   You can also double-click to edit, add a team or remove one (it lists what would be
   orphaned and asks first).

2. **Add our roster** and 3. **Add opponent rosters** (Rosters pill). One file can hold
   any number of teams, in `data/rosters.csv`:

   | column | example | notes |
   |---|---|---|
   | team_id | `MAR` | must exist in teams.csv |
   | name | `Jace Hollis` | display name |
   | tm_name | `Hollis, Jace` | exactly as TrackMan writes it. Blank is filled as `Last, First`; check it against the first TrackMan file |
   | number | `12` | optional |
   | position | `OF` | P, C, IF, OF, UT or two-way like `P/OF` |
   | bats | `L` | R, L or S |
   | throws | `R` | R or L |
   | school | `Hanover College` | optional (summer ball: college team) |
   | class_year | `Jr` | optional |
   | status | `Active` | Active or Inactive (left the team, injured, temp) |

   Remove player marks him Inactive; Delete permanently is for mistakes. Opponent rosters
   change during the summer, so it's worth re-importing them every couple of weeks.

4. **Import league schedule** (League schedule pill). Every league game, not just ours,
   in `data/league_schedule.csv`:

   | column | example |
   |---|---|
   | date | `2027-06-04` |
   | time | `7:05 PM` |
   | home_team | `MAR` (team_id) |
   | away_team | `WIL` (team_id) |
   | location | `Hooker Field` |
   | home_score / away_score | blank until played |

5. **Build our schedule** (same pill). Makes `data/schedule.csv` from every league game we
   play and creates the report folders. It shows a summary first ("12 new games, 3
   updated, 0 removed"). Running it again keeps existing game ids, results and folders and
   only adds new games or updates time and location.
6. **Create logins** (Logins from roster pill, admin). Makes a player login for every
   active player on our roster who doesn't have one: username is first initial plus last
   name (`jhollis`), with a random 8-character temporary password. The passwords are shown
   **once** with a Download CSV button and are never saved anywhere; only the hashes go in
   `data/users.csv`. Delete the downloaded file after sending the passwords out. Players
   can't reset their own passwords; reset them in Add & manage > Logins.
7. **Set TrackMan codes for every team** (Teams pill).
8. **Clear demo data** (admin). Type `CLEAR` and press the button. It removes only what
   `make_demo_data.R` made (demo logins, games and their folders, TrackMan files, box
   scores, library items, teams, rosters and league schedule) and never the owner login.
   From RStudio, `source("scripts/start_season.R")` does the same and asks
   `Type CLEAR to continue:` first.

Before the first game, Home shows the Opening Day countdown, Schedule shows the full
season with the next game highlighted, and Pitching and Hitting say there's no TrackMan
data yet.

## After each game

1. **Add & manage > Box scores:** enter the line score, our batting and our pitching (or
   press **Prefill from TrackMan** and fix it against the official box score), then save.
   Saving also fills in the schedule result.
2. **Add & manage > TrackMan files:** clean and upload the game's TrackMan CSV.
3. **Game files:** attach the official box score file (whole team), staff reports
   (coaches only) and each player's own report (one player).
4. Publish: the **Publish to website** button, or `source("deploy.R")`.

## Box scores and Stats

Box scores are the one source for results, the record and the season stats. Each game's
box score is stored in `data/box/<game_id>_line.csv`, `_batting.csv`, `_pitching.csv` and
`_info.csv` (IP is stored as outs).

The **Box scores** sub-tab defaults to the next game missing one. It has:

- **Line score:** runs by inning plus H and E for both teams.
- **Our batting** and **Our pitching** grids: add players from the roster, move them up
  or down, double-click a cell to edit. IP is typed like `6.2` (six and two thirds).
- **Copy last game's lineup** fills the batting grid with the last game's order.
- **Prefill from TrackMan** fills only empty cells from that game's TrackMan file; cells
  you've typed are left alone.
- **Checks:** red checks (for example our batters' R not adding up to our runs, ER more
  than R, or a win without exactly one W) block saving. Yellow ones are warnings, like
  pitching outs not matching the innings in a rain-shortened or walk-off game.
- **Bulk import:** templates for the line score, batting and pitching, if you'd rather
  fill a spreadsheet.

Formulas on the Stats page:

- PA = AB + BB + HBP + SF + SH. AVG = H / AB. OBP = (H + BB + HBP) / (AB + BB + HBP + SF).
  SLG = total bases / AB.
- ERA = 27 x ER / outs. WHIP = (BB + H) / IP. K/9 and BB/9 per 27 outs. GS = he pitched
  first for us.

The Stats header shows the record (overall, home, away, last 10, streak) and notes any
played game still missing a box score.

## Adding users

The easiest ways are **Season setup > Logins from roster** for players and
**Add & manage > Logins** (admin) for anyone. From R:

```r
source("scripts/add_user.R")
add_user("jhollis", "Jace Hollis", "player", "a-strong-password", tm_name = "Hollis, Jace")
add_roster("roster.csv")   # columns: username,name,role,password (tm_name optional)
remove_user("jhollis")
```

**Name in TrackMan** (`tm_name`) is how TrackMan spells the player, often
`Last, First`. A player's reports and TrackMan data are found by that name, so it must
match TrackMan exactly. In Add & manage > Logins it's a dropdown with our roster first.
Never commit `roster.csv` or `data/users.csv` (both are in `.gitignore`).

## The schedule

`data/schedule.csv` has one row per game: `date, time, opponent, home_away, location, result`
(`game_id` is written by the app to keep ids stable). Build it from the league schedule
(Before the season, step 5) or edit it in **Add & manage > Schedule**. The result is
filled in when you save a box score, or you can type something like `W 6-3`; either way
the league schedule's score is updated too.

`source("scripts/make_game_folders.R")` creates `reports/games/<game_id>/coaches/` for
every game. The game id is `YYYY-MM-DD_Opponent` with punctuation removed; the second game
of a doubleheader gets `_G2`.

## Where game files go

```
reports/games/<game_id>/                  whole team sees it (box scores)
reports/games/<game_id>/coaches/          coaches and admin only
reports/games/<game_id>/players/<slug>/   that one player, plus coaches and admin
```

The slug is the player's Name in TrackMan in lowercase with `_` between words
(`Hollis, Jace` becomes `hollis_jace`).

**The file name decides the report type**, checked in this order: `box` (Box score),
`ump` (Umpire report), `pitch` (Pitcher report), `hit` or `bat` (Hitter report),
anything else is Other. Posting a box score, pitcher, hitter or umpire report replaces
the old one of the same type for the same audience, whatever its file extension. An
uploaded box score file shows on the game page as **Official box score**, next to the
box score entered in the app.

## Add & manage

- **Box scores:** enter or fix a game's box score (see Box scores and Stats).
- **Game files:** pick a game, what the file is and who it's for (whole team, coaches
  only or one player), choose the file and optionally type the result. Box scores
  default to the whole team, everything else to coaches only.
- **Scouting library:** add a report with title, category, opponent, player, date,
  visibility and notes, or delete one. Naming a player makes a Team report visible only
  to that player and the coaches.
- **TrackMan files:** upload one or more TrackMan CSVs. Files missing required columns
  are refused with a list of what's missing, and names or team codes that aren't on any
  roster are flagged. Delete a file to drop it from the season.
- **Schedule:** add a game, double-click Time, Location or Result to edit, remove a
  game (its report files stay on disk) or replace the whole schedule from a CSV.
- **Season setup:** teams, rosters, league schedule, logins from roster and clear demo
  data (see Before the season).
- **Logins (admin):** add or reset a login with its Name in TrackMan, or remove one.

On the laptop the admin also gets a **Publish to website** button once rsconnect is set
up (see `deploy.R`).

## Plugging in the Python reports

The pitcher, hitter, umpire and scouting reports come from separate Python scripts.
The app never runs Python; it only shows the files they produce.
`python/report_paths.py` (standard library only) saves them in the right place:

```python
from report_paths import box_score_path, pitcher_report_path, hitter_report_path, \
    umpire_report_path, add_scouting_report

pitcher_report_path("2027-06-04", "OPP_ONE")                        # staff copy, coaches/
pitcher_report_path("2027-06-04", "OPPONE", player="Carver, Eli")   # team_id works too
box_score_path("2027-06-04", "OPP_ONE")                             # whole team
add_scouting_report("advance.pdf", "OPP_TWO advance", "Advance scouting", opponent="OPP_TWO")
```

- Save as **PDF** when possible: it previews in the app and opens cleanly on phones.
  HTML (for example Plotly) also previews, and PNG shows as an image.
- The opponent is either its name exactly as in `schedule.csv` or its `team_id` from
  `data/teams.csv` (turned into the short name for you). The helper warns if the game id
  isn't in the schedule.
- `python python/test_report_paths.py` checks the ids and slugs match the R app.
- `python/example_usage.py` is a working example (needs matplotlib).

With the Python reports, the after-game routine is: enter the box score, run the Python
reports, add the TrackMan CSV, then `source("deploy.R")`.

## Changing the logo or photo

- Replace `www/logo.png` (transparent background) if the team logo ever changes, and
  `www/favicon.png` (64 x 64) for the browser tab.
- Replace `www/field.jpg` to change the photo behind the login screen and the Home
  banner. Keep it under about 1920 px wide and 400 KB.

## Publishing (shinyapps.io)

Set up rsconnect once as described at the top of `deploy.R`, then `source("deploy.R")`.
It ships `app.R`, `R/`, `data/`, `reports/` and `www/`.

**Hosting caveat:** shinyapps.io resets its disk when the app restarts or redeploys,
so anything uploaded through the live site can disappear. Enter box scores and add
reports on the laptop and then deploy. If coaches need to upload from the road, the
upgrade path is storing files in Google Drive or Dropbox. With a roster of 30+ users,
check shinyapps.io's active-hours limits for your plan.

Keep the GitHub repo **private**: real TrackMan files and reports can be committed while
it is private, but `data/users.csv` and any plain-text roster must never be committed.

## File structure

```
app.R                     UI, branding CSS and the server that ties the tabs together
R/config.R                settings (folders, colors, categories, owner, PLAYERS_SEE_TEAM_STATS)
R/auth.R                  login helpers + login screen
R/admin.R                 roles and game-file posting
R/manage.R                the Add & manage tab
R/manage_setup.R          Add & manage > Season setup
R/setup.R                 teams, rosters, league schedule, logins from roster, demo clearing
R/boxscore.R              box score storage, checks, entry and the box score page
R/stats.R                 the Stats tab (batting, pitching, record, game logs)
R/teams.R                 the Teams tab
R/workspaces.R            the Pitching and Hitting workspaces
R/analysis.R              workspace charts and tables (heat-map grid, trends, spray chart)
R/data.R                  TrackMan loading, game list, scouting library index
R/postgame.R              single-game stats + charts (Game report sub-tabs)
R/season.R                small stat helpers
R/schedule.R              schedule loading + per-game report folders
scripts/                  add_user.R, make_game_folders.R, make_demo_data.R, start_season.R
python/                   report_paths.py, its test and an example
www/                      logo.png, favicon.png, field.jpg
deploy.R                  publish to shinyapps.io
data/                     schedule.csv, teams.csv, rosters.csv, league_schedule.csv,
                          users.csv (not committed), trackman/, box/
reports/                  games/, files/, index.csv
```

## Ideas for version 2

- Add the Stuff+ model as a column in the Stuff leaderboard
- PDF export of a game report
- Opponent box scores, so the Teams tab can show their stats too
