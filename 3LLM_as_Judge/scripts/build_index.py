#!/usr/bin/env python3
"""Build the file index for the LLM-as-Judge analysis.

The script scans the randomized SAS rating bundle and links each blind model
output to the paper's task ID and human-rating model label.
"""

from __future__ import annotations

import argparse
import csv
import json
import re
from collections import Counter, defaultdict
from pathlib import Path


PROJECT_ROOT = Path(__file__).resolve().parents[1]
DEFAULT_RANDOMIZED_ROOT = Path("SAS_measure_2024_output_randomized")
DEFAULT_HUMAN_RATING_ROOT = Path("human_rating_files")

BUNDLE_MAP = {
    "X": {"author": "YH", "offset": 0, "expected_tasks": 60},
    "Y": {"author": "XS", "offset": 60, "expected_tasks": 72},
    "Z": {"author": "LL", "offset": 132, "expected_tasks": 75},
}

MODEL_RE = re.compile(r"[/\\]PD\d+[/\\](GPT35|GPT4|Llama)[/\\]")


def first_path(paths: list[Path]) -> str:
    return str(paths[0]) if paths else ""


def extract_true_model(log_path: Path) -> str:
    text = log_path.read_text(errors="ignore")
    match = MODEL_RE.search(text)
    if not match:
        raise ValueError(f"Could not extract true model from {log_path}")
    return match.group(1)


def load_human_pairs(human_rating_root: Path) -> dict[str, set[tuple[int, str]]]:
    pairs: dict[str, set[tuple[int, str]]] = {}
    for group_file in ["group1_rating.csv", "group2_rating.csv", "group3_rating.csv"]:
        path = human_rating_root / group_file
        with path.open(newline="") as f:
            rows = list(csv.DictReader(f))
        counts = Counter((int(row["ID"]), row["Model"]) for row in rows)
        bad = {pair: count for pair, count in counts.items() if count != 3}
        if bad:
            raise ValueError(f"Unexpected human rater counts in {path}: {bad}")
        pairs[group_file] = set(counts)
    return pairs


def build_rows(randomized_root: Path) -> list[dict[str, object]]:
    rows: list[dict[str, object]] = []
    for bundle, meta in BUNDLE_MAP.items():
        bundle_dir = randomized_root / bundle
        task_dirs = sorted(
            [p for p in bundle_dir.glob("PD*") if p.is_dir()],
            key=lambda p: int(p.name[2:]),
        )
        if len(task_dirs) != meta["expected_tasks"]:
            raise ValueError(
                f"Expected {meta['expected_tasks']} tasks in {bundle_dir}, found {len(task_dirs)}"
            )

        for task_dir in task_dirs:
            local_id = int(task_dir.name[2:])
            global_id = int(meta["offset"]) + local_id
            problem_path = task_dir / f"PD{local_id:04d}.txt"
            ref_dir = task_dir / "SASCode"
            ref_log = ref_dir / f"SC{local_id:04d}.log"
            ref_lst = ref_dir / f"SC{local_id:04d}.lst"
            ref_pdf = ref_dir / f"SC{local_id:04d}.pdf"

            for model_dir in sorted(task_dir.glob("Model*")):
                if not model_dir.is_dir():
                    continue
                log_paths = sorted(model_dir.glob("*.log"))
                if len(log_paths) != 1:
                    raise ValueError(f"Expected exactly one log in {model_dir}, found {len(log_paths)}")
                candidate_log = log_paths[0]
                candidate_lst = sorted(model_dir.glob("*.lst"))
                candidate_pdf = sorted(model_dir.glob("*.pdf"))
                true_model = extract_true_model(candidate_log)

                rows.append(
                    {
                        "global_id": global_id,
                        "bundle": bundle,
                        "author": meta["author"],
                        "local_id": local_id,
                        "pd_dir": str(task_dir),
                        "blind_model": model_dir.name,
                        "true_model": true_model,
                        "problem_txt_path": str(problem_path) if problem_path.exists() else "",
                        "reference_log_path": str(ref_log) if ref_log.exists() else "",
                        "reference_lst_path": str(ref_lst) if ref_lst.exists() else "",
                        "reference_pdf_path": str(ref_pdf) if ref_pdf.exists() else "",
                        "candidate_log_path": str(candidate_log),
                        "candidate_lst_path": first_path(candidate_lst),
                        "candidate_pdf_path": first_path(candidate_pdf),
                        "has_candidate_lst": bool(candidate_lst),
                        "has_candidate_pdf": bool(candidate_pdf),
                        "has_candidate_output": bool(candidate_lst or candidate_pdf),
                    }
                )

    rows.sort(key=lambda r: (int(r["global_id"]), str(r["blind_model"])))
    return rows


def validate(rows: list[dict[str, object]], human_pairs: dict[str, set[tuple[int, str]]]) -> dict[str, object]:
    row_pairs = {(int(row["global_id"]), str(row["true_model"])) for row in rows}
    per_global = defaultdict(list)
    for row in rows:
        per_global[int(row["global_id"])].append(str(row["true_model"]))

    validation = {
        "row_count": len(rows),
        "unique_global_ids": len(per_global),
        "bundle_counts": Counter(str(row["bundle"]) for row in rows),
        "author_counts": Counter(str(row["author"]) for row in rows),
        "true_model_counts": Counter(str(row["true_model"]) for row in rows),
        "blind_model_counts": Counter(str(row["blind_model"]) for row in rows),
        "candidate_log_missing": sum(1 for row in rows if not row["candidate_log_path"]),
        "candidate_lst_missing": sum(1 for row in rows if not row["candidate_lst_path"]),
        "candidate_pdf_missing": sum(1 for row in rows if not row["candidate_pdf_path"]),
        "candidate_output_missing": sum(1 for row in rows if not row["has_candidate_output"]),
        "reference_log_missing": sum(1 for row in rows if not row["reference_log_path"]),
        "reference_lst_missing": sum(1 for row in rows if not row["reference_lst_path"]),
        "reference_pdf_missing": sum(1 for row in rows if not row["reference_pdf_path"]),
        "global_ids_without_three_models": {
            gid: sorted(models)
            for gid, models in per_global.items()
            if sorted(models) != ["GPT35", "GPT4", "Llama"]
        },
        "human_pair_mismatches": {
            group_file: {
                "index_minus_human": sorted(row_pairs - pairs),
                "human_minus_index": sorted(pairs - row_pairs),
            }
            for group_file, pairs in human_pairs.items()
        },
    }

    return validation


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--randomized-root",
        type=Path,
        default=DEFAULT_RANDOMIZED_ROOT,
        help="Root containing randomized bundle directories X, Y, and Z.",
    )
    parser.add_argument(
        "--human-rating-root",
        type=Path,
        default=DEFAULT_HUMAN_RATING_ROOT,
        help="Directory containing group1_rating.csv, group2_rating.csv, and group3_rating.csv.",
    )
    parser.add_argument(
        "--output-dir",
        type=Path,
        default=PROJECT_ROOT / "data",
        help="Directory for index.csv and index_validation.json.",
    )
    return parser.parse_args()


def main() -> None:
    args = parse_args()
    data_dir = args.output_dir
    data_dir.mkdir(exist_ok=True)

    human_pairs = load_human_pairs(args.human_rating_root)
    rows = build_rows(args.randomized_root)
    validation = validate(rows, human_pairs)

    index_path = data_dir / "index.csv"
    with index_path.open("w", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=list(rows[0].keys()))
        writer.writeheader()
        writer.writerows(rows)

    validation_path = data_dir / "index_validation.json"
    with validation_path.open("w") as f:
        json.dump(validation, f, indent=2, sort_keys=True)

    print(f"Wrote {index_path}")
    print(f"Wrote {validation_path}")
    print(json.dumps(validation, indent=2, sort_keys=True))


if __name__ == "__main__":
    main()
