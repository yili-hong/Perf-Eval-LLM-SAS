import argparse
import textwrap
from pathlib import Path

import matplotlib

matplotlib.use("Agg")

import matplotlib.pyplot as plt
import pandas as pd

ROOT = Path(__file__).resolve().parents[1]
INPUT_FILE = ROOT / "results/bootstrap_analysis/cell_discrepancies.csv"
OUTPUT_DIR = ROOT / "results/rater_discrepancy"

FIGURE_SIZE = (9, 12)
POINT_COLOR = "#356b9a"
POINT_SIZE = 9
POINT_ALPHA = 0.28
FONT_SIZE = 10
AXIS_LIMITS = (-0.5, 6)

CRITERIA = {
    "C1_1": "Data/model Structure",
    "C1_2": "Data/variable Correctness",
    "C1_3": "Model and Output",
    "C1_4": "Readability and Structure",
    "C1_5": "Code Conciseness",
    "C2_1": "Variable/dataset Error",
    "C2_2": "Other Error/warning",
    "C3_1": "Output Correctness",
    "C3_2": "Relevance/conciseness",
    "C3_3": "Output Redundancy",
}


def calculate_deviation():
    scores = pd.read_csv(INPUT_FILE)
    human = scores[["human_1", "human_2", "human_3"]]

    if human.isna().any().any() or scores["judge_score"].isna().any():
        raise ValueError("Each observation needs three human scores and one judge score.")
    if scores.duplicated(["ID", "Model", "Criterion"]).any():
        raise ValueError("Duplicate task/model/criterion observations in the input.")
    if set(scores["Criterion"]) != set(CRITERIA):
        raise ValueError("The input must contain the ten expected criteria.")

    scores["human_mean"] = human.mean(axis=1)
    scores["human_sd"] = human.std(axis=1, ddof=1)
    scores["judge_deviation"] = (
        scores["judge_score"] - scores["human_mean"]
    ).abs()
    return scores


def plot_criteria(scores, output_dir):
    plt.rcParams.update({"font.size": FONT_SIZE})
    fig, axes = plt.subplots(4, 3, figsize=FIGURE_SIZE, sharex=True, sharey=True)

    for question, (criterion, ax) in enumerate(zip(CRITERIA, axes.flat), start=1):
        part = scores.loc[scores["Criterion"] == criterion]
        ax.scatter(
            part["human_sd"],
            part["judge_deviation"],
            s=POINT_SIZE,
            alpha=POINT_ALPHA,
            color=POINT_COLOR,
            edgecolors="none",
        )

        title = f"Q{question}: {CRITERIA[criterion]}"
        ax.set_title(textwrap.fill(title, width=25))
        ax.set_xlim(AXIS_LIMITS)
        ax.set_ylim(AXIS_LIMITS)
        ax.set_aspect("equal", adjustable="box")
        ax.plot(
            AXIS_LIMITS,
            AXIS_LIMITS,
            color="gray",
            linestyle="--",
            linewidth=1,
            zorder=1,
        )
        ax.grid(alpha=0.18)

    # Leave the last two panels blank.
    for ax in axes.flat[len(CRITERIA):]:
        ax.set_visible(False)

    # Label the lowest occupied panel in each column.
    for ax in (axes[3, 0], axes[2, 1], axes[2, 2]):
        ax.set_xlabel("SD of three human ratings")
        ax.tick_params(axis="x", labelbottom=True)

    for ax in axes[:, 0]:
        ax.set_ylabel("|Judge score − mean human score|")

    panel_sizes = scores.groupby("Criterion").size()
    note = "Darker points indicate more overlapping observations."
    if panel_sizes.nunique() == 1:
        note = (
            f"Each panel contains {panel_sizes.iloc[0]} task–model observations.\n"
            + note
        )
    fig.text(0.5, 0.015, note, ha="center", fontsize=FONT_SIZE)
    fig.tight_layout(rect=(0, 0.09, 1, 1))

    output_dir.mkdir(parents=True, exist_ok=True)
    path = output_dir / "judge_deviation_vs_human_sd.pdf"
    fig.savefig(path, dpi=220)
    print(path)
    plt.close(fig)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(
        description="Plot judge deviation against human rating variability."
    )
    parser.add_argument("--output-dir", type=Path, default=OUTPUT_DIR)
    args = parser.parse_args()
    plot_criteria(calculate_deviation(), args.output_dir)
