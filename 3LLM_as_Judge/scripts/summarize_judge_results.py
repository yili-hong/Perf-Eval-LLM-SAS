#!/usr/bin/env python3
"""Summarize judge scores and compare them with human scores."""

from __future__ import annotations

import argparse
import csv
import json
import math
import textwrap
from collections import Counter, defaultdict
from pathlib import Path
from typing import Any


PROJECT_ROOT = Path(__file__).resolve().parents[1]

CRITERION_MAP = {
    "C1_1": ("g1", "Q1", "Data/model Structure"),
    "C1_2": ("g1", "Q2", "Data/variable Correctness"),
    "C1_3": ("g1", "Q3", "Model and Output"),
    "C1_4": ("g1", "Q4", "Readability and Structure"),
    "C1_5": ("g1", "Q5", "Code Conciseness"),
    "C2_1": ("g2", "Q6", "Variable/dataset Error"),
    "C2_2": ("g2", "Q7", "Other Error/warning"),
    "C3_1": ("g3", "Q8", "Output Correctness"),
    "C3_2": ("g3", "Q9", "Relevance/conciseness"),
    "C3_3": ("g3", "Q10", "Output Redundancy"),
}

QUESTION_LABEL = {question: label for _, question, label in CRITERION_MAP.values()}
GROUP_LABEL = {
    "g1": "Group 1: Code Correctness and Readability",
    "g2": "Group 2: Executability",
    "g3": "Group 3: Output Correctness and Quality",
}


def read_jsonl(path: Path) -> list[dict[str, Any]]:
    rows = []
    with path.open() as f:
        for line in f:
            if line.strip():
                rows.append(json.loads(line))
    return rows


def write_csv(path: Path, rows: list[dict[str, Any]], fieldnames: list[str]) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=fieldnames)
        writer.writeheader()
        writer.writerows(rows)


def load_human_scores(path: Path) -> list[dict[str, Any]]:
    rows: list[dict[str, Any]] = []
    with path.open(newline="") as f:
        reader = csv.DictReader(f)
        fieldnames = set(reader.fieldnames or [])
        original_format = {"ID", "Model", "Criterion", "Score"}.issubset(fieldnames)
        summary_format = {
            "global_id",
            "true_model",
            "group",
            "criterion",
            "human_mean",
        }.issubset(fieldnames)
        if not original_format and not summary_format:
            raise ValueError(
                "Human scores must use either the original rating format "
                "(ID, Model, Criterion, Score) or human_scores_long.csv format."
            )

        for row in reader:
            if original_format:
                group, question, label = CRITERION_MAP[row["Criterion"]]
                rows.append(
                    {
                        "global_id": int(row["ID"]),
                        "true_model": row["Model"],
                        "group": group,
                        "group_label": GROUP_LABEL[group],
                        "criterion": question,
                        "criterion_label": label,
                        "human_mean": float(row["Score"]),
                        "human_source_criterion": row["Criterion"],
                    }
                )
            else:
                question = row["criterion"]
                group = row["group"]
                rows.append(
                    {
                        "global_id": int(row["global_id"]),
                        "true_model": row["true_model"],
                        "group": group,
                        "group_label": row.get("group_label") or GROUP_LABEL[group],
                        "criterion": question,
                        "criterion_label": row.get("criterion_label") or QUESTION_LABEL[question],
                        "human_mean": float(row["human_mean"]),
                        "human_source_criterion": row.get("human_source_criterion", ""),
                    }
                )
    return rows


def judge_scores_long(rows: list[dict[str, Any]], run_id: str) -> list[dict[str, Any]]:
    out: list[dict[str, Any]] = []
    for row in rows:
        scores = (row.get("parsed_response") or {}).get("scores") or {}
        rationale = (row.get("parsed_response") or {}).get("rationale") or {}
        for question, score in scores.items():
            group = row["group"]
            out.append(
                {
                    "run_id": run_id,
                    "global_id": int(row["global_id"]),
                    "true_model": row["true_model"],
                    "blind_model": row["blind_model"],
                    "group": group,
                    "group_label": GROUP_LABEL[group],
                    "criterion": question,
                    "criterion_label": QUESTION_LABEL[question],
                    "judge_score": float(score),
                    "status": row["status"],
                    "parse_status": row.get("parse_status", ""),
                    "judge_model": row["model"],
                    "backend": row["backend"],
                    "has_candidate_output": row["has_candidate_output"],
                    "bundle": row["bundle"],
                    "author": row["author"],
                    "local_id": row["local_id"],
                    "rationale": rationale.get(question, ""),
                }
            )
    return out


def merge_human_and_judge_scores(
    human_rows: list[dict[str, Any]],
    judge_rows: list[dict[str, Any]],
) -> list[dict[str, Any]]:
    human_by_key = {
        (row["global_id"], row["true_model"], row["criterion"]): row
        for row in human_rows
    }

    merged: list[dict[str, Any]] = []
    for row in judge_rows:
        key = (row["global_id"], row["true_model"], row["criterion"])
        human = human_by_key[key]
        error = row["judge_score"] - human["human_mean"]
        merged.append(
            {
                **row,
                "human_mean": human["human_mean"],
                "human_source_criterion": human["human_source_criterion"],
                "error": error,
                "absolute_error": abs(error),
                "percentage_error": abs(error) / 5 * 100,
                "accuracy": (1 - abs(error) / 5) * 100,
            }
        )

    return merged


def pearson(x: list[float], y: list[float]) -> float | None:
    if len(x) < 2:
        return None
    mx = sum(x) / len(x)
    my = sum(y) / len(y)
    sx = math.sqrt(sum((v - mx) ** 2 for v in x))
    sy = math.sqrt(sum((v - my) ** 2 for v in y))
    if sx == 0 or sy == 0:
        return None
    return sum((a - mx) * (b - my) for a, b in zip(x, y)) / (sx * sy)


def metrics(rows: list[dict[str, Any]], run_id: str, level_fields: list[str]) -> list[dict[str, Any]]:
    grouped: dict[tuple[Any, ...], list[dict[str, Any]]] = defaultdict(list)
    for row in rows:
        grouped[tuple(row[field] for field in level_fields)].append(row)

    out: list[dict[str, Any]] = []
    for key, group_rows in grouped.items():
        abs_errors = [float(row["absolute_error"]) for row in group_rows]
        errors = [float(row["error"]) for row in group_rows]
        human = [float(row["human_mean"]) for row in group_rows]
        judge = [float(row["judge_score"]) for row in group_rows]
        mae = sum(abs_errors) / len(abs_errors)
        rmse = math.sqrt(sum(error**2 for error in errors) / len(errors))
        pct_error = mae / 5 * 100
        record = {"run_id": run_id}
        record.update({field: value for field, value in zip(level_fields, key)})
        record.update(
            {
                "n": len(group_rows),
                "mae": mae,
                "percentage_error": pct_error,
                "accuracy": 100 - pct_error,
                "bias": sum(errors) / len(errors),
                "rmse": rmse,
                "correlation": pearson(human, judge),
                "n_rule_applied": sum(
                    1 for row in group_rows if row["status"] == "rule_applied_missing_output"
                ),
                "rule_applied_percent": 100
                * sum(1 for row in group_rows if row["status"] == "rule_applied_missing_output")
                / len(group_rows),
            }
        )
        out.append(record)
    return out


def run_summary_rows(
    raw_rows: list[dict[str, Any]],
    run_id: str,
    judge_results_path: Path,
) -> tuple[list[dict[str, Any]], list[dict[str, Any]]]:
    status_counts = Counter(row["status"] for row in raw_rows)
    group_counts = Counter(row["group"] for row in raw_rows)
    try:
        judge_results_label = str(judge_results_path.resolve().relative_to(PROJECT_ROOT))
    except ValueError:
        judge_results_label = str(judge_results_path)

    run_summary = [
        {
            "run_id": run_id,
            "judge_model": raw_rows[0]["model"] if raw_rows else "",
            "backend": raw_rows[0]["backend"] if raw_rows else "",
            "n_tasks": len({row["global_id"] for row in raw_rows}),
            "n_candidate_rows": len({(row["global_id"], row["blind_model"]) for row in raw_rows}),
            "n_group_records_expected": 1863,
            "n_group_records_observed": len(raw_rows),
            "n_model_called_ok": status_counts["ok"],
            "n_rule_applied": status_counts["rule_applied_missing_output"],
            "n_failed": status_counts["request_failed"],
            "n_invalid_scores": status_counts["invalid_scores"],
            "judge_results_jsonl": judge_results_label,
        }
    ]

    group_status = []
    for group in ["g1", "g2", "g3"]:
        group_rows = [row for row in raw_rows if row["group"] == group]
        counts = Counter(row["status"] for row in group_rows)
        group_status.append(
            {
                "run_id": run_id,
                "group": group,
                "group_label": GROUP_LABEL[group],
                "n_expected": 621,
                "n_observed": group_counts[group],
                "n_model_called_ok": counts["ok"],
                "n_rule_applied": counts["rule_applied_missing_output"],
                "n_failed": counts["request_failed"],
                "n_invalid_scores": counts["invalid_scores"],
                "completion_rate": group_counts[group] / 621,
            }
        )

    return run_summary, group_status


def make_radar_plot(path: Path, rows: list[dict[str, Any]]) -> None:
    try:
        import matplotlib
        matplotlib.use("Agg")
        import matplotlib.pyplot as plt
        import numpy as np
    except ImportError:
        return

    criteria = [f"Q{i}" for i in range(1, 11)]
    rows_by_q = {row["criterion"]: row for row in rows}
    values = [float(rows_by_q[q]["accuracy"]) for q in criteria]
    group_by_q = {q: rows_by_q[q]["group"] for q in criteria}
    group_labels = {
        "g1": "Group 1: Code Quality",
        "g2": "Group 2: Code Executability",
        "g3": "Group 3: Output Quality",
    }
    group_colors = {"g1": "#008080", "g2": "#2600C1", "g3": "#A500C1"}
    group_fonts = {"g1": "Times New Roman", "g2": "Arial", "g3": "Georgia"}
    group_markers = {"g1": "*", "g2": "^", "g3": "h"}
    labels = [textwrap.fill(f"{q}: {rows_by_q[q]['criterion_label']}", width=35)
              for q in criteria]
    angles = np.linspace(0, 2 * np.pi, len(criteria), endpoint=False)
    values_closed = values + [values[0]]
    angles_closed = np.concatenate([angles, [angles[0]]])

    fig, ax = plt.subplots(figsize=(7, 7), subplot_kw={"polar": True})
    ax.set_theta_offset(np.pi / 2)
    ax.set_theta_direction(-1)
    ax.plot(angles_closed, values_closed, linewidth=2, marker="o",
            color="#4c78a8", label="LLM-as-a-Judge")
    ax.fill(angles_closed, values_closed, color="#4c78a8", alpha=0.15)
    ax.set_xticks(angles)
    tick_labels = ax.set_xticklabels(labels, fontsize=18, fontname="Times New Roman")
    
    ax.tick_params(axis="x", pad=14)
    for tick, q, angle in zip(tick_labels, criteria, angles):
        group = group_by_q[q]
        tick.set_color(group_colors[group])
        tick.set_fontname(group_fonts[group])
        # Keep long labels outside the circle.
        if 0 < angle < np.pi:
            tick.set_horizontalalignment("left")
        elif angle > np.pi:
            tick.set_horizontalalignment("right")
    ax.set_ylim(0, 100)
    ax.set_yticks([20, 40, 60, 80, 100])
    ax.set_yticklabels(["20%", "40%", "60%", "80%", "100%"])
    fig.subplots_adjust(top=0.82, bottom=0.18)
    fig.legend(loc="upper center", bbox_to_anchor=(0.5, 0.98),
               fontsize=18, frameon=False)
    group_handles = [
        plt.Line2D([], [], linestyle="None", marker=group_markers[group],
                   color=color, markersize=10, markeredgewidth=1.2, label=group_labels[group])
        for group, color in group_colors.items()
    ]
    group_legend = fig.legend(handles=group_handles, loc="lower center",
               bbox_to_anchor=(0.5, 0.02), ncol=3,
               prop={"family": "Times New Roman", "size": 18},
               columnspacing=1, handlelength=1, handletextpad=0.5, frameon=False)
    for text, group in zip(group_legend.get_texts(), group_colors):
        text.set_color(group_colors[group])
        text.set_fontname(group_fonts[group])
    # Add each group's marker beside its question label.
    fig.canvas.draw()
    renderer = fig.canvas.get_renderer()
    for tick, q in zip(tick_labels, criteria):
        group = group_by_q[q]
        bounds = tick.get_window_extent(renderer)
        x, y = fig.transFigure.inverted().transform(
            (bounds.x0 - 9 * fig.dpi / 72, (bounds.y0 + bounds.y1) / 2))
        fig.add_artist(plt.Line2D([x], [y], transform=fig.transFigure,
            marker=group_markers[group], color=group_colors[group],
            markersize=8, markeredgewidth=1.2, linestyle="None", clip_on=False))
    path.parent.mkdir(parents=True, exist_ok=True)
    fig.savefig(path, bbox_inches="tight")
    plt.close(fig)


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--judge-results",
        type=Path,
        default=PROJECT_ROOT / "results/local_judge/openai-api_gpt-5.4-mini_full207_clean_extraction_fixed.jsonl",
    )
    parser.add_argument(
        "--human-scores",
        type=Path,
        default=PROJECT_ROOT / "results/summary_extraction_fixed/human_scores_long.csv",
        help="Original human ratings CSV or the included human_scores_long.csv.",
    )
    parser.add_argument("--output-dir", type=Path, default=PROJECT_ROOT / "results/summary_extraction_fixed")
    parser.add_argument(
        "--radar-output",
        type=Path,
        default=None,
        help="Optional path for the radar plot PDF.",
    )
    parser.add_argument("--run-id", default="openai-api_gpt-5.4-mini_full207_clean_extraction_fixed")
    return parser.parse_args()


def main() -> None:
    args = parse_args()
    raw_rows = read_jsonl(args.judge_results)
    human_rows = load_human_scores(args.human_scores)
    judge_rows = judge_scores_long(raw_rows, args.run_id)
    merged = merge_human_and_judge_scores(human_rows, judge_rows)
    run_summary, group_status = run_summary_rows(raw_rows, args.run_id, args.judge_results)

    overall = metrics(merged, args.run_id, [])
    by_group = metrics(merged, args.run_id, ["group", "group_label"])
    by_criterion = metrics(merged, args.run_id, ["group", "group_label", "criterion", "criterion_label"])
    by_criterion.sort(key=lambda row: int(row["criterion"][1:]))
    by_group.sort(key=lambda row: row["group"])

    radar_rows = [
        {
            "criterion": row["criterion"],
            "criterion_label": row["criterion_label"],
            "group": row["group"],
            "group_label": row["group_label"],
            "mae": row["mae"],
            "percentage_error": row["percentage_error"],
            "accuracy": row["accuracy"],
        }
        for row in by_criterion
    ]

    out = args.output_dir
    write_csv(out / "run_summary.csv", run_summary, list(run_summary[0].keys()))
    write_csv(out / "group_run_status.csv", group_status, list(group_status[0].keys()))
    write_csv(out / "judge_scores_long.csv", judge_rows, list(judge_rows[0].keys()))
    write_csv(out / "human_scores_long.csv", human_rows, list(human_rows[0].keys()))
    write_csv(out / "human_judge_merged.csv", merged, list(merged[0].keys()))
    write_csv(out / "metrics_overall.csv", overall, list(overall[0].keys()))
    write_csv(out / "metrics_by_group.csv", by_group, list(by_group[0].keys()))
    write_csv(out / "metrics_by_criterion.csv", by_criterion, list(by_criterion[0].keys()))
    write_csv(out / "radar_accuracy.csv", radar_rows, list(radar_rows[0].keys()))
    make_radar_plot(args.radar_output or (out / "llm_judge_radar_accuracy.pdf"), radar_rows)

    print(f"Wrote summary files to {out}")


if __name__ == "__main__":
    main()
