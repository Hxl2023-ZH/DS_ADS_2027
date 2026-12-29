"""Rebuild the selected DS/ADS analyses and three plates from time_scale2.csv.
Run: python reproduce.py  (or --plots-only to use the saved output tables).
Original figures 7, 6, 2 and 10 -> A–D; original figures 1 and 3 -> S1 and S2.
"""
from pathlib import Path
import argparse
import hashlib
import os
import shutil
import subprocess
from itertools import permutations
from math import factorial

import numpy as np
import pandas as pd
from scipy.stats import spearmanr, false_discovery_control

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent
INPUT = HERE / "time_scale2.csv"
DATA = ROOT / "Data"
FIGURES = ROOT / "Figures"
ENV = ["AS", "sewage", "reservoir", "marine", "spring"]
PAIRS = {"CBASS": "Anti_CBASS", "Cas": "Anti_CRISPR", "Dnd": "Anti_Dnd",
         "Gabija": "Anti_Gabija", "Pycsar": "Anti_Pycsar", "RM": "Anti_RM",
         "Retron": "Anti_Retron", "Thoeris": "Anti_Thoeris"}
TOL = 1e-12


def read_input(path):
    """One row per recorded environment, sampling occasion and system pair."""
    df = pd.read_csv(path, encoding="utf-8-sig", dtype=str)
    cols = ["Environment", "Sample_ID", "Time", "DS", "ADS", "DS_TPM", "ADS_TPM"]
    df = df[cols].apply(lambda c: c.str.strip()).replace("", np.nan)
    if df.isna().any().any():
        raise ValueError("Missing input fields. Zeros and missing values are distinct.")
    for side in ["DS_TPM", "ADS_TPM"]:
        df[side] = pd.to_numeric(df[side], errors="raise")
        if (df[side] < 0).any() or not np.isfinite(df[side]).all():
            raise ValueError(f"Invalid abundance in {side}.")
    if set(df.Environment) != set(ENV) or not df.DS.map(PAIRS).eq(df.ADS).all():
        raise ValueError("Check environment names and the DS–ADS mapping.")
    month = df.Time.str.fullmatch(r"\d{6}")
    df["date"] = pd.to_datetime(df.Time.where(~month), format="mixed")
    df.loc[month, "date"] = pd.to_datetime(df.loc[month, "Time"], format="%Y%m")
    key = ["Environment", "date"]
    if (df.duplicated(key + ["DS"]).any() or
            df.groupby(key).Sample_ID.nunique().ne(1).any() or
            df[key + ["Sample_ID"]].drop_duplicates().Sample_ID.duplicated().any()):
        raise ValueError("Duplicate records or nonunique sample dates, check the design.")
    return df


def exact(env, x, y):
    """Test exchangeability of entire ADS trajectories among DS labels, within environment."""
    n, k = x.shape
    if not x.index.equals(y.index) or x.shape != y.shape or n < 3:
        raise ValueError(f"{env}: invalid date alignment or dimensions.")
    if any((v.nunique() < 2).any() or v.isna().any().any() for v in (x, y)):
        raise ValueError(f"{env}: missing date-type cell or constant trajectory.")
    # All k x k same-date correlations use the same n dates and tied midranks.
    r = np.array([[spearmanr(x[u], y[v]).statistic for v in y] for u in x])
    matrix = [dict(environment=env, DS=u, ADS=v, designated=(i == j),
                   n_dates=n, rho=r[i, j]) for i, u in enumerate(x) for j, v in enumerate(y)]
    observed = float(r.diagonal().mean())
    result = dict(environment=env, n_dates=n, n_pairs=k, T_obs=observed,
                  null_mean=np.nan, delta=np.nan, n_assignments=factorial(k),
                  extreme=np.nan, p_exact=np.nan, status="one pair only")
    if k == 1:
        return result, matrix, None
    # pi[j] identifies the intact ADS series assigned to DS j. Identity is first.
    indices = np.array(list(permutations(range(k))), dtype=int)
    values = r[np.arange(k), indices].mean(axis=1)
    center = r.mean()
    if not (np.isclose(values.mean(), center, atol=TOL, rtol=0) and
            np.isclose(values[0], observed, atol=TOL, rtol=0) and
            len(values) == factorial(k)):
        raise RuntimeError("Assignment enumeration failed.")
    if np.ptp(values) <= TOL:
        raise ValueError("Constant permutation statistic.")
    # Include the observed assignment and ties. This is exhaustive, not Monte Carlo.
    extreme = np.abs(values - center) >= abs(observed - center) - TOL
    result.update(null_mean=center, delta=observed-center, extreme=int(extreme.sum()),
                  p_exact=float(extreme.mean()), status="exact one-to-one")
    dist = pd.DataFrame(dict(environment=env, T=values, extreme_two_sided=extreme,
                             is_observed=(np.arange(len(values)) == 0),
                             ds_order="|".join(x.columns),
                             ads_order=["|".join(y.columns.to_numpy()[i]) for i in indices]))
    return result, matrix, dist


def analyse(df, dest):
    summaries, series, correlations, matrices, distributions = [], [], [], [], []
    for env in ENV:
        g = df.loc[df.Environment == env]
        names = [u for u in PAIRS if u in set(g.DS)]
        x = g.pivot(index="date", columns="DS", values="DS_TPM")[names].sort_index()
        y = g.pivot(index="date", columns="ADS", values="ADS_TPM")[
            [PAIRS[u] for u in names]].sort_index()
        test, matrix, dist = exact(env, x, y)
        summaries.append(test)
        matrices.extend(matrix)
        if dist is not None:
            distributions.append(dist)
        dates = pd.DataFrame(index=x.index)
        dates["environment"] = env
        for side, frame in [("DS", x), ("ADS", y)]:
            dates[side + "_mean"] = frame.mean(axis=1)
            # Standardize each individual system through time before averaging.
            z = (frame - frame.mean()) / frame.std(ddof=0)
            dates[side + "_z"] = z.mean(axis=1)
        dates["gap_days"] = dates.index.to_series().diff().dt.days
        series.append(dates.reset_index())
        for metric in ("mean", "z"):
            rho = spearmanr(dates["DS_" + metric], dates["ADS_" + metric]).statistic
            correlations.append(dict(environment=env, metric=metric, n_types=len(names),
                                     n=len(x), rho=rho, inference="descriptive only"))
    summary = pd.DataFrame(summaries)
    valid = summary.p_exact.notna()
    summary.loc[valid, "q_bh"] = false_discovery_control(summary.loc[valid, "p_exact"], method="bh")
    summary["bh_n"] = valid.sum()
    for name, frame in [("05_series", pd.concat(series)), ("06_correlations", pd.DataFrame(correlations)),
                        ("07_pairwise_rho", pd.DataFrame(matrices)), ("08_exact", summary)]:
        frame.to_csv(dest / f"{name}.csv", index=False, na_rep="NA", encoding="utf-8")
    pd.concat(distributions).to_csv(dest / "09_assignments.csv.gz", index=False,
                                    compression={"method": "gzip", "mtime": 0})
    print(summary[["environment", "n_dates", "n_pairs", "T_obs", "p_exact", "q_bh"]].to_string(index=False))


def run_model(rscript, input_file, dest):
    r = rscript or os.environ.get("RSCRIPT") or shutil.which("Rscript")
    if not r and Path("D:/R/R-4.5.1/bin/Rscript.exe").is_file():
        r = "D:/R/R-4.5.1/bin/Rscript.exe"
    if not r:
        raise SystemExit('Rscript not found. Supply --rscript "path/to/Rscript" or use --plots-only.')
    env = os.environ.copy()
    if os.name == "nt":
        env["LC_ALL"] = env["LANG"] = "English_United States.utf8"
    subprocess.run([r, str(HERE / "fit_selected.R"), str(input_file), str(dest)],
                   check=True, env=env)


def check_tables(dest):
    design = pd.read_csv(dest / "01_design.csv").set_index("Environment").loc[ENV]
    result = pd.read_csv(dest / "08_exact.csv").set_index("environment").loc[ENV]
    if not (np.array_equal(design.dates, result.n_dates) and
            np.array_equal(design.pairs, result.n_pairs) and
            np.array_equal(design.rows, result.n_dates * result.n_pairs)):
        raise ValueError("Different samples or pair counts in the R and Python analyses.")
    tables = pd.read_csv(dest / "04_comparison.csv")
    if len(tables) != 7 or int(tables.query("model=='log1p_primary'").n.iloc[0]) != design.rows.sum():
        raise ValueError("Check model sizes.")
    print(f"{design.dates.sum()} occasions, {design.rows.sum()} records, "
          f"{tables.singular.sum()} of {len(tables)} selected fits singular.")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", type=Path, default=INPUT, help="Source CSV (same design).")
    parser.add_argument("--rscript", help="Full path to Rscript.exe, if needed.")
    parser.add_argument("--plots-only", action="store_true", help="Redraw from supplied Data tables.")
    parser.add_argument("--formats", nargs="+", choices=["pdf", "svg", "tif", "png"],
                        default=["pdf", "svg", "tif", "png"])
    args = parser.parse_args()
    if args.plots_only and args.input != INPUT:
        parser.error("--plots-only reads existing Data tables and cannot take a new input.")
    DATA.mkdir(exist_ok=True)
    FIGURES.mkdir(exist_ok=True)
    if not args.plots_only:
        path = args.input.resolve()
        print(f"Input: {path}\nSHA-256: {hashlib.sha256(path.read_bytes()).hexdigest()}", flush=True)
        df = read_input(path)
        run_model(args.rscript, path, DATA)
        analyse(df, DATA)
    check_tables(DATA)
    from draw_figures import render
    render(DATA, FIGURES, args.formats)
    print(f"Completed. See {FIGURES}")


if __name__ == "__main__":
    main()
