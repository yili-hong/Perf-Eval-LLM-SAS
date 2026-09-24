#!/usr/bin/env python3
"""Build human-matched LLM judge input files.

This script prepares prompt inputs only. It does not call any LLM API and does
not modify the source rating repository.
"""

from __future__ import annotations

import csv
import json
import os
import re
import statistics
import subprocess
from pathlib import Path
from typing import Any


PROJECT_ROOT = Path(__file__).resolve().parents[1]
DATA_DIR = PROJECT_ROOT / "data"
INDEX_PATH = DATA_DIR / "index.csv"

MODEL_LEAK_RE = re.compile(
    r"\b(GPT35|GPT4|Llama|GPT-3\.5|GPT-4|Llama[- ]?3(?:\.1)?(?:[- ]?70B)?)\b",
    re.I,
)
WINDOWS_PATH_RE = re.compile(r"(?<![A-Za-z])[A-Za-z]:[\\/][^\s\"',;)]+")
UNIX_HOME_RE = "/" + "Users" + "/"
UNIX_PATH_RE = re.compile(re.escape(UNIX_HOME_RE) + r"[^\s\"',;)]+")
PROJECT_PATH_RE = re.compile(
    r"\b(?:"
    r"AI_STAT_SAS|DataCollection_correct|SAS_measure_2024_output|"
    r"AI-STAT-Data-New-main|GitHub_AI-STAT-Data-New"
    r")\b"
)
NUMBERED_SOURCE_RE = re.compile(r"^\s*(\d+)\s+(.*)$")
NUMBERED_CONTINUATION_RE = re.compile(r"^\s*(\d+)\s*!\s?(.*)$")
SOURCE_NOISE_RE = re.compile(
    r"^(?:"
    r"rows created in\b|"
    r"records were read from\b|"
    r"observations read from\b|"
    r"the data set\b.*\bobservations and\b.*\bvariables\b|"
    r"the minimum record length was\b|"
    r"the maximum record length was\b|"
    r"the sas system used:\b|"
    r"the data set .* was successfully created\b|"
    r"data statement used\b|"
    r"procedure .* used\b|"
    r"there were\b.*\bobservations read from\b|"
    r"writing ods pdf output to disk destination\b|"
    r"ods pdf printed\b|"
    r"ods pdf close;?\b"
    r")",
    re.I,
)
SAS_SOURCE_KEYWORD_RE = re.compile(
    r"\b(?:"
    r"proc|data|run|quit|model|class|var|tables|means|output|set|where|if|then|else|"
    r"input|informat|format|infile|ods|title|axis|vbar|scatter|plot|keep|drop|rename|"
    r"select|create|from|by|merge|retain|label|weight"
    r")\b",
    re.I,
)
METADATA_ROW_RE = re.compile(r"^\s*(?:User|Messages):", re.I)

GROUP_SPECS = {
    "g1": {
        "condition": "group1_code_quality",
        "questions": ["Q1", "Q2", "Q3", "Q4", "Q5"],
        "fields": [
            "task_description",
            "reference_sas_code",
            "candidate_sas_code",
        ],
    },
    "g2": {
        "condition": "group2_executability",
        "questions": ["Q6", "Q7"],
        "fields": [
            "task_description",
            "reference_sas_code",
            "candidate_sas_code",
            "candidate_sas_log",
        ],
    },
    "g3": {
        "condition": "group3_output_quality",
        "questions": ["Q8", "Q9", "Q10"],
        "fields": [
            "task_description",
            "reference_sas_code",
            "candidate_sas_code",
            "candidate_sas_log",
            "reference_output_source",
            "reference_output",
            "candidate_output_source",
            "candidate_output",
        ],
    },
}


def source_path(path: str) -> Path:
    return Path(os.path.expandvars(path))


def read_text(path: str) -> str:
    if not path:
        return ""
    return source_path(path).read_text(errors="ignore")


def pdf_to_text(path: str) -> str:
    if not path:
        return ""
    result = subprocess.run(
        ["pdftotext", str(source_path(path)), "-"],
        capture_output=True,
        text=True,
        check=False,
    )
    if result.returncode != 0:
        return f"[PDF_TEXT_EXTRACTION_FAILED]\n{result.stderr.strip()}"
    return result.stdout


def clean_leaks(text: str) -> str:
    text = MODEL_LEAK_RE.sub("[MODEL_NAME_REMOVED]", text)
    text = WINDOWS_PATH_RE.sub("[PATH]", text)
    text = UNIX_PATH_RE.sub("[PATH]", text)
    text = PROJECT_PATH_RE.sub("[PROJECT_NAME_REMOVED]", text)
    return text


def trim_sas_boilerplate(log_text: str) -> str:
    """Drop SAS session/license text before the first numbered ODS PDF line."""
    lines = log_text.splitlines()
    for i, line in enumerate(lines):
        if re.match(r"^\s*1\s+ODS PDF\b", line):
            return "\n".join(lines[i:])
    return log_text


def normalize_ws(text: str) -> str:
    text = text.replace("\r\n", "\n").replace("\r", "\n")
    text = re.sub(r"\n{4,}", "\n\n\n", text)
    return text.strip()


def is_raw_data_log_row(content: str) -> bool:
    stripped = content.strip()
    if not stripped:
        return False
    if METADATA_ROW_RE.match(stripped):
        return True
    if SAS_SOURCE_KEYWORD_RE.search(stripped):
        return False

    comma_count = stripped.count(",")
    if comma_count < 3:
        return False

    tokens = [token.strip() for token in stripped.split(",")]
    numeric_or_missing = 0
    for token in tokens:
        if token.upper() in {"NA", "."}:
            numeric_or_missing += 1
        elif re.fullmatch(r"[-+]?\d+(?:\.\d+)?(?:[Ee][-+]?\d+)?(?:\s+\d+)?", token):
            numeric_or_missing += 1

    return numeric_or_missing / len(tokens) >= 0.6


def extract_sas_source(log_text: str) -> str:
    source_lines: list[str] = []
    last_source_number = 0
    for line in log_text.splitlines():
        continuation = NUMBERED_CONTINUATION_RE.match(line)
        if continuation and source_lines and int(continuation.group(1)) == last_source_number:
            source_lines[-1] = f"{source_lines[-1]} {continuation.group(2).strip()}".rstrip()
            continue

        match = NUMBERED_SOURCE_RE.match(line)
        if match:
            source_number = int(match.group(1))
            content = match.group(2).rstrip()
            if SOURCE_NOISE_RE.match(content.strip()):
                continue
            if is_raw_data_log_row(content):
                continue
            if source_number <= last_source_number:
                continue
            if "The SAS System" in content:
                continue
            source_lines.append(content)
            last_source_number = source_number

    return "\n".join(source_lines)


def strip_execution_wrapper(source: str) -> str:
    lines = [line.rstrip() for line in source.splitlines()]

    start = 0
    generated_data_step_seen = False
    for i, line in enumerate(lines):
        if "%let _EFIERR_" in line:
            generated_data_step_seen = True
        if generated_data_step_seen and re.match(r"^\s*run\s*;\s*$", line, re.I):
            start = i + 1
            break

    if start == 0:
        for i, line in enumerate(lines):
            if re.match(r"^\s*proc import\b", line, re.I):
                for j in range(i + 1, len(lines)):
                    if re.match(r"^\s*run\s*;\s*$", lines[j], re.I):
                        start = j + 1
                        break
                break

    kept: list[str] = []
    for line in lines[start:]:
        if re.match(r"^\s*ods\s+(pdf|graphics)\b", line, re.I):
            continue
        if re.match(r"^\s*quit\s*;\s*$", line, re.I) and not kept:
            continue
        kept.append(line)

    while kept and not kept[0].strip():
        kept.pop(0)
    while kept and not kept[-1].strip():
        kept.pop()

    return normalize_ws("\n".join(kept))


def analysis_code_from_log(path: str) -> str:
    return clean_leaks(strip_execution_wrapper(extract_sas_source(read_text(path))))


def cleaned_log(path: str) -> str:
    return normalize_ws(clean_leaks(trim_sas_boilerplate(read_text(path))))


def output_text(lst_path: str, pdf_path: str) -> tuple[str, str]:
    if lst_path:
        return normalize_ws(clean_leaks(read_text(lst_path))), "lst"
    if pdf_path:
        return normalize_ws(clean_leaks(pdf_to_text(pdf_path))), "pdf"
    return "[NO_OUTPUT_FILE_AVAILABLE]", "missing"


def load_index() -> list[dict[str, str]]:
    with INDEX_PATH.open(newline="") as f:
        return list(csv.DictReader(f))


def base_metadata(row: dict[str, str]) -> dict[str, Any]:
    return {
        "global_id": int(row["global_id"]),
        "bundle": row["bundle"],
        "author": row["author"],
        "local_id": int(row["local_id"]),
        "blind_model": row["blind_model"],
        "true_model": row["true_model"],
        "has_candidate_lst": row["has_candidate_lst"] == "True",
        "has_candidate_pdf": row["has_candidate_pdf"] == "True",
        "has_candidate_output": row["has_candidate_output"] == "True",
    }


def build_group_record(
    group: str,
    metadata: dict[str, Any],
    prompt_inputs: dict[str, str],
) -> dict[str, Any]:
    spec = GROUP_SPECS[group]
    return {
        **metadata,
        "judge_condition": spec["condition"],
        "target_questions": spec["questions"],
        "prompt_inputs": {field: prompt_inputs[field] for field in spec["fields"]},
    }


def build_records(rows: list[dict[str, str]]) -> dict[str, list[dict[str, Any]]]:
    records = {"g1": [], "g2": [], "g3": []}

    for row in rows:
        task_description = normalize_ws(clean_leaks(read_text(row["problem_txt_path"])))
        reference_code = analysis_code_from_log(row["reference_log_path"])
        candidate_code = analysis_code_from_log(row["candidate_log_path"])
        candidate_log = cleaned_log(row["candidate_log_path"])
        reference_output, reference_output_source = output_text(
            row["reference_lst_path"],
            row["reference_pdf_path"],
        )
        candidate_output, candidate_output_source = output_text(
            row["candidate_lst_path"],
            row["candidate_pdf_path"],
        )
        metadata = base_metadata(row)
        prompt_inputs = {
            "task_description": task_description,
            "reference_sas_code": reference_code,
            "candidate_sas_code": candidate_code,
            "candidate_sas_log": candidate_log,
            "reference_output_source": reference_output_source,
            "reference_output": reference_output,
            "candidate_output_source": candidate_output_source,
            "candidate_output": candidate_output,
        }

        for group in records:
            records[group].append(build_group_record(group, metadata, prompt_inputs))

    return records


def write_jsonl(path: Path, rows: list[dict[str, Any]]) -> None:
    with path.open("w") as f:
        for row in rows:
            f.write(json.dumps(row, ensure_ascii=True) + "\n")


def prompt_text(record: dict[str, Any]) -> str:
    values: list[str] = []
    for value in record["prompt_inputs"].values():
        if isinstance(value, str):
            values.append(value)
    return "\n".join(values)


def length_stats(lengths: list[int]) -> dict[str, int]:
    return {
        "min": min(lengths),
        "median": int(statistics.median(lengths)),
        "p95": sorted(lengths)[int(0.95 * (len(lengths) - 1))],
        "max": max(lengths),
    }


def validate(records: dict[str, list[dict[str, Any]]]) -> dict[str, Any]:
    leak_patterns = {
        "model_names": re.compile(r"\b(GPT35|GPT4|Llama|GPT-3\.5|GPT-4)\b", re.I),
        "absolute_paths": re.compile(
            re.escape(UNIX_HOME_RE) + r"[^/]+|(?<![A-Za-z])[A-Za-z]:[\\/]"
        ),
        "source_project_names": PROJECT_PATH_RE,
    }
    validation: dict[str, Any] = {}
    for group, group_records in records.items():
        lengths = [len(json.dumps(record["prompt_inputs"], ensure_ascii=True)) for record in group_records]
        leaks: dict[str, list[dict[str, Any]]] = {}
        for leak_name, pattern in leak_patterns.items():
            hits = []
            for record in group_records:
                text = prompt_text(record)
                if pattern.search(text):
                    hits.append(
                        {
                            "global_id": record["global_id"],
                            "blind_model": record["blind_model"],
                            "true_model": record["true_model"],
                        }
                    )
            leaks[leak_name] = hits[:20]

        validation[group] = {
            "row_count": len(group_records),
            "empty_task_description": sum(
                1 for record in group_records if not record["prompt_inputs"]["task_description"]
            ),
            "empty_reference_code": sum(
                1 for record in group_records if not record["prompt_inputs"]["reference_sas_code"]
            ),
            "empty_candidate_code": sum(
                1 for record in group_records if not record["prompt_inputs"]["candidate_sas_code"]
            ),
            "candidate_output_missing": sum(
                1
                for record in group_records
                if record["prompt_inputs"].get("candidate_output_source") == "missing"
            ),
            "prompt_char_lengths": length_stats(lengths),
            "leak_examples_first_20": leaks,
        }

    return validation


def main() -> None:
    rows = load_index()
    records = build_records(rows)

    output_paths = {
        "g1": DATA_DIR / "judge_inputs_g1.jsonl",
        "g2": DATA_DIR / "judge_inputs_g2.jsonl",
        "g3": DATA_DIR / "judge_inputs_g3.jsonl",
    }
    for group, path in output_paths.items():
        write_jsonl(path, records[group])

    validation = validate(records)
    validation_path = DATA_DIR / "judge_inputs_validation.json"
    with validation_path.open("w") as f:
        json.dump(validation, f, indent=2, sort_keys=True)

    for path in output_paths.values():
        print(f"Wrote {path}")
    print(f"Wrote {validation_path}")
    print(json.dumps(validation, indent=2, sort_keys=True))


if __name__ == "__main__":
    main()
