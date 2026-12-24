"""Fetching and reshaping Understat schedule data.

Mirrors notebooks/07_monte_carlo_simulation.ipynb Sections C, D and G
(fetch_live_schedule, wide_to_long). Historical seasons are read from the
committed data/app/history.csv, built once by build_history() below, so the
update job only ever hits the network for the current season.
"""
import pandas as pd
import requests
import soccerdata as sd

from . import config

UNDERSTAT_URL = "https://understat.com/"
# When Understat is in maintenance it answers EVERY url with a 200 and this
# placeholder page instead of JSON, so the only way to tell an outage apart
# from a real parsing bug is to look at the body.
OFFLINE_MARKERS = ("we will come back soon", "errors.css")


class UpstreamUnavailable(RuntimeError):
    """Understat did not return usable data. Not a defect in this project."""


def understat_is_offline() -> bool:
    """True only if Understat positively identifies itself as down. Anything
    else (a block, a challenge page, a network error) returns False so the
    original exception still surfaces as a real failure."""
    try:
        body = requests.get(UNDERSTAT_URL, timeout=20).text.lower()
    except requests.RequestException:
        return False
    return any(m in body for m in OFFLINE_MARKERS)

RESHAPE_COLS = [
    "league", "season", "game_id", "date", "team", "opponent",
    "venue", "xG", "xGA", "scored", "conceded",
]


def wide_to_long(sched: pd.DataFrame) -> pd.DataFrame:
    """One row per match becomes two rows, one per team. Matches NB07's wide_to_long."""
    home = sched.rename(columns={
        "home_team": "team", "away_team": "opponent",
        "home_goals": "scored", "away_goals": "conceded",
        "home_xg": "xG", "away_xg": "xGA",
    })
    home["venue"] = "home"
    away = sched.rename(columns={
        "away_team": "team", "home_team": "opponent",
        "away_goals": "scored", "home_goals": "conceded",
        "away_xg": "xG", "home_xg": "xGA",
    })
    away["venue"] = "away"
    long = pd.concat([home[RESHAPE_COLS], away[RESHAPE_COLS]], ignore_index=True)
    for c in ["scored", "conceded", "xG", "xGA"]:
        long[c] = long[c].astype("float64")
    return long.sort_values(["team", "season", "date"]).reset_index(drop=True)


def fetch_schedule(seasons, no_cache: bool = False) -> pd.DataFrame:
    """Raw Understat schedule for the given season(s), wide format, one row per match.

    Raises UpstreamUnavailable if Understat is serving its maintenance page, so
    callers can treat an outage as "nothing to do today" rather than a crash.
    Any other failure propagates unchanged.
    """
    u = sd.Understat(leagues=config.LEAGUE, seasons=seasons, no_cache=no_cache)
    try:
        sched = u.read_schedule().reset_index()
    except Exception as exc:
        if understat_is_offline():
            raise UpstreamUnavailable(
                "Understat is serving its maintenance page, so no match data is "
                "available. This is an outage at the data source, not a fault in "
                "this pipeline."
            ) from exc
        raise
    sched["date"] = pd.to_datetime(sched["date"])
    return sched


def build_history() -> pd.DataFrame:
    """Historical long-format schedule, 2019-20 through 2025-26, all 20 teams.

    Reads from the local soccerdata cache, no network call for these completed
    seasons. Run this once (or whenever ARTETA_SEASONS changes, i.e. at season
    rollover) to refresh data/app/history.csv. The update job reads that
    committed file instead of calling this.
    """
    sched = fetch_schedule(config.ARTETA_SEASONS, no_cache=False)
    return wide_to_long(sched)


def load_history() -> pd.DataFrame:
    """Committed historical table, data/app/history.csv."""
    path = config.DATA_APP_DIR / "history.csv"
    df = pd.read_csv(path)
    df["date"] = pd.to_datetime(df["date"])
    df["season"] = df["season"].astype(str)
    return df


def fetch_current_season() -> pd.DataFrame:
    """Live pull of the current season. no_cache=True so a stale cached copy
    from before this gameweek is never served (soccerdata otherwise caches
    the first response it ever saw for a season).

    Understat is the only source. A football-data.co.uk fallback was built and
    measured in December 2026 and rejected: it changes which club the model
    makes title favourite. See decisions_log.md, "Why the live predictor has no
    fallback data source".
    """
    sched = fetch_schedule(config.CURRENT_SEASON, no_cache=True)
    return wide_to_long(sched)


def build_combined(history_df: pd.DataFrame, current_df: pd.DataFrame) -> pd.DataFrame:
    """History plus the current season's long-format rows (played and not),
    ready for features.build_features(). Matches NB07 Section G's `combined`."""
    combined = pd.concat([history_df[RESHAPE_COLS], current_df[RESHAPE_COLS]], ignore_index=True)
    for c in ["scored", "conceded", "xG", "xGA"]:
        combined[c] = combined[c].astype("float64")
    return combined.sort_values(["team", "season", "date"]).reset_index(drop=True)


if __name__ == "__main__":
    # One-off / rollover use: rebuild data/app/history.csv from the local cache.
    history = build_history()
    config.DATA_APP_DIR.mkdir(parents=True, exist_ok=True)
    out_path = config.DATA_APP_DIR / "history.csv"
    history.to_csv(out_path, index=False)
    print(f"Wrote {out_path} : {history.shape}")
