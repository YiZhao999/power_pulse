import pandas as pd

AID_VOTE_PATH = "aid_vote.csv"
GALLUP_PATH = "gallup.csv"
OUTPUT_PATH = "panel_merged.csv"

# ---------------------------------------------------------------------------
# 1. Known country-name variants: map gallup.csv spelling -> aid_vote.csv spelling
#    (only add entries here if you find a real match; verified mismatches that
#    truly don't exist in aid_vote.csv are listed in the docstring above)
# ---------------------------------------------------------------------------
COUNTRY_NAME_MAP = {
    # "gallup_name": "aid_vote_name"
    # Example format if you find an equivalent later, e.g.:
    # "Congo - Brazzaville": "Congo, Rep.",
}


def load_aid_vote(path: str) -> pd.DataFrame:
    df = pd.read_csv(path)
    df = df.rename(columns={"Countryname": "Country"})
    df["Country"] = df["Country"].str.strip()
    df["year"] = df["year"].astype(int)
    return df


def load_gallup(path: str) -> pd.DataFrame:
    # utf-8-sig handles the BOM character at the start of the file
    df = pd.read_csv(path, encoding="utf-8-sig")
    df["Country"] = df["Country"].str.strip()

    gallup_year_cols = [c for c in df.columns if c.startswith("gallup_us_")]

    long_df = df.melt(
        id_vars=["Country", "Region", "Category (Table 4)"],
        value_vars=gallup_year_cols,
        var_name="year_suffix",
        value_name="gallup_us_pct",
    )

    # "gallup_us_17" -> 2017, "gallup_us_23" -> 2023
    long_df["year"] = long_df["year_suffix"].str.extract(r"(\d+)$").astype(int) + 2000
    long_df = long_df.drop(columns="year_suffix")

    return long_df


def standardize_names(df: pd.DataFrame, mapping: dict) -> pd.DataFrame:
    df = df.copy()
    df["Country"] = df["Country"].replace(mapping)
    return df


def build_panel(aid_vote: pd.DataFrame, gallup: pd.DataFrame) -> pd.DataFrame:
    # Keep the full Gallup country-year grid (2017-2023) as the backbone
    panel = gallup.merge(
        aid_vote,
        on=["Country", "year"],
        how="left",
    )

    panel = panel.rename(columns={"year": "Year"})
    panel = panel.sort_values(["Country", "Year"]).reset_index(drop=True)

    cols = [
        "Country", "Year", "Region", "Category (Table 4)",
        "CHN_comm", "USA_comm",     # aid variables
        "ChinaAgree", "USAgree",    # UN vote-agreement variables
        "gallup_us_pct",            # gallup variable
    ]
    panel = panel[[c for c in cols if c in panel.columns]]
    return panel


def main():
    aid_vote = load_aid_vote(AID_VOTE_PATH)
    gallup = load_gallup(GALLUP_PATH)

    gallup = standardize_names(gallup, COUNTRY_NAME_MAP)
    aid_vote = standardize_names(aid_vote, COUNTRY_NAME_MAP)

    panel = build_panel(aid_vote, gallup)

    # Quick diagnostics
    n_countries = panel["Country"].nunique()
    n_years = panel["Year"].nunique()
    print(f"Panel shape: {panel.shape} ({n_countries} countries x {n_years} years)")
    missing_aid = panel[panel["CHN_comm"].isna()]["Country"].unique()
    print(f"Countries with ANY missing aid/vote data: {len(missing_aid)}")
    print(sorted(missing_aid))

    panel.to_csv(OUTPUT_PATH, index=False)
    print(f"Saved merged panel to {OUTPUT_PATH}")


if __name__ == "__main__":
    main()