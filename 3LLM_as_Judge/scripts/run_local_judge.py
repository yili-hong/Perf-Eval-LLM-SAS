#!/usr/bin/env python3
"""Run the LLM-as-judge pipeline with a local or OpenAI API model server.

Supported backends:

- Ollama: http://localhost:11434/api/generate
- OpenAI-compatible local servers: http://localhost:1234/v1/chat/completions
- OpenAI API: https://api.openai.com/v1/chat/completions

The script is resumable and can also render prompts without calling a model.
"""

from __future__ import annotations

import argparse
import datetime as dt
import json
import os
import re
import sys
import time
import urllib.error
import urllib.request
from pathlib import Path
from typing import Any


PROJECT_ROOT = Path(__file__).resolve().parents[1]
DATA_DIR = PROJECT_ROOT / "data"
PROMPT_DIR = PROJECT_ROOT / "prompts"
RESULTS_DIR = PROJECT_ROOT / "results"

GROUP_CONFIG = {
    "g1": {
        "input": DATA_DIR / "judge_inputs_g1.jsonl",
        "prompt": PROMPT_DIR / "group1_code_quality.md",
        "questions": ["Q1", "Q2", "Q3", "Q4", "Q5"],
        "condition": "group1_code_quality",
    },
    "g2": {
        "input": DATA_DIR / "judge_inputs_g2.jsonl",
        "prompt": PROMPT_DIR / "group2_executability.md",
        "questions": ["Q6", "Q7"],
        "condition": "group2_executability",
    },
    "g3": {
        "input": DATA_DIR / "judge_inputs_g3.jsonl",
        "prompt": PROMPT_DIR / "group3_output_quality.md",
        "questions": ["Q8", "Q9", "Q10"],
        "condition": "group3_output_quality",
    },
}

DEFAULT_MAX_FIELD_CHARS = {
    "candidate_sas_log": 60000,
    "reference_output": 60000,
    "candidate_output": 60000,
}


def now_iso() -> str:
    return dt.datetime.now(dt.timezone.utc).isoformat()


def slug(value: str) -> str:
    return re.sub(r"[^A-Za-z0-9_.-]+", "_", value).strip("_")


def read_jsonl(path: Path) -> list[dict[str, Any]]:
    rows: list[dict[str, Any]] = []
    with path.open() as f:
        for line in f:
            rows.append(json.loads(line))
    return rows


def append_jsonl(path: Path, row: dict[str, Any]) -> None:
    with path.open("a") as f:
        f.write(json.dumps(row, ensure_ascii=True) + "\n")


def load_completed(path: Path) -> set[tuple[str, int, str]]:
    if not path.exists():
        return set()
    completed: set[tuple[str, int, str]] = set()
    with path.open() as f:
        for line in f:
            try:
                row = json.loads(line)
            except json.JSONDecodeError:
                continue
            completed.add((row["group"], int(row["global_id"]), row["blind_model"]))
    return completed


def truncate_middle(text: str, max_chars: int) -> tuple[str, bool]:
    if max_chars <= 0 or len(text) <= max_chars:
        return text, False
    head = max_chars // 2
    tail = max_chars - head
    omitted = len(text) - max_chars
    marker = f"\n\n[TRUNCATED_FOR_LENGTH: {omitted} characters omitted from the middle]\n\n"
    return text[:head] + marker + text[-tail:], True


def compress_log(text: str, max_chars: int) -> tuple[str, bool]:
    if max_chars <= 0 or len(text) <= max_chars:
        return text, False

    issue_patterns = [
        "ERROR:",
        "WARNING:",
        "NOTE: Invalid",
        "NOTE: The SAS System stopped processing",
    ]
    windows: list[tuple[int, int]] = [
        (0, min(12000, len(text))),
        (max(0, len(text) - 12000), len(text)),
    ]
    for pattern in issue_patterns:
        for match in re.finditer(re.escape(pattern), text):
            windows.append((max(0, match.start() - 1200), min(len(text), match.end() + 1800)))
            if len(windows) >= 80:
                break
        if len(windows) >= 80:
            break

    windows.sort()
    merged: list[tuple[int, int]] = []
    for start, end in windows:
        if not merged or start > merged[-1][1]:
            merged.append((start, end))
        else:
            merged[-1] = (merged[-1][0], max(merged[-1][1], end))

    parts: list[str] = []
    previous_end = 0
    for start, end in merged:
        if start > previous_end:
            parts.append(
                f"\n\n[TRUNCATED_LOG_SECTION: {start - previous_end} characters omitted]\n\n"
            )
        parts.append(text[start:end])
        previous_end = end
        if sum(len(part) for part in parts) >= max_chars:
            break
    if previous_end < len(text):
        parts.append(f"\n\n[TRUNCATED_LOG_SECTION: {len(text) - previous_end} characters omitted]\n\n")

    compressed = "".join(parts)
    if len(compressed) > max_chars:
        compressed, _ = truncate_middle(compressed, max_chars)
    return compressed, True


def prepare_prompt_inputs(
    prompt_inputs: dict[str, Any],
    max_field_chars: int,
) -> tuple[dict[str, Any], dict[str, bool]]:
    prepared: dict[str, Any] = {}
    truncated: dict[str, bool] = {}
    for key, value in prompt_inputs.items():
        if not isinstance(value, str):
            prepared[key] = value
            truncated[key] = False
            continue
        limit = max_field_chars if key in DEFAULT_MAX_FIELD_CHARS else 0
        if key == "candidate_sas_log":
            new_value, was_truncated = compress_log(value, limit)
        elif limit:
            new_value, was_truncated = truncate_middle(value, limit)
        else:
            new_value, was_truncated = value, False
        prepared[key] = new_value
        truncated[key] = was_truncated
    return prepared, truncated


def render_prompt(
    group: str,
    record: dict[str, Any],
    max_field_chars: int,
) -> tuple[str, dict[str, bool]]:
    template = GROUP_CONFIG[group]["prompt"].read_text()
    prompt_inputs, truncated = prepare_prompt_inputs(record["prompt_inputs"], max_field_chars)
    evidence = json.dumps(prompt_inputs, ensure_ascii=False, indent=2)
    metadata = {
        "global_id": record["global_id"],
        "bundle": record["bundle"],
        "author": record["author"],
        "local_id": record["local_id"],
        "blind_model": record["blind_model"],
        "has_candidate_output": record["has_candidate_output"],
        "target_questions": GROUP_CONFIG[group]["questions"],
    }
    prompt = (
        f"{template}\n\n"
        "## Case Metadata\n\n"
        f"{json.dumps(metadata, ensure_ascii=False, indent=2)}\n\n"
        "## Evidence\n\n"
        f"{evidence}\n"
    )
    return prompt, truncated


def result_metadata(
    args: argparse.Namespace,
    group: str,
    record: dict[str, Any],
    truncated: dict[str, bool],
) -> dict[str, Any]:
    return {
        "timestamp_utc": now_iso(),
        "backend": args.backend,
        "model": args.model,
        "group": group,
        "condition": GROUP_CONFIG[group]["condition"],
        "global_id": record["global_id"],
        "bundle": record["bundle"],
        "author": record["author"],
        "local_id": record["local_id"],
        "blind_model": record["blind_model"],
        "true_model": record["true_model"],
        "has_candidate_output": record["has_candidate_output"],
        "target_questions": GROUP_CONFIG[group]["questions"],
        "truncated_fields": truncated,
    }


def missing_output_rule_result(group: str, record: dict[str, Any]) -> dict[str, Any] | None:
    if record["has_candidate_output"]:
        return None
    if group == "g2":
        scores = {"Q6": 0, "Q7": 0}
        rationale = {
            "Q6": "No candidate output is available; missing-output rule assigns Q6 = 0.",
            "Q7": "No candidate output is available; missing-output rule assigns Q7 = 0.",
        }
    elif group == "g3":
        scores = {"Q8": 0, "Q9": 0, "Q10": 0}
        rationale = {
            "Q8": "No candidate output is available; missing-output rule assigns Q8 = 0.",
            "Q9": "No candidate output is available; missing-output rule assigns Q9 = 0.",
            "Q10": "No candidate output is available; missing-output rule assigns Q10 = 0.",
        }
    else:
        return None
    return {"scores": scores, "rationale": rationale}


def post_json(
    url: str,
    payload: dict[str, Any],
    timeout: int,
    headers: dict[str, str] | None = None,
) -> dict[str, Any]:
    data = json.dumps(payload).encode("utf-8")
    request_headers = {"Content-Type": "application/json"}
    if headers:
        request_headers.update(headers)
    request = urllib.request.Request(url, data=data, headers=request_headers)
    with urllib.request.urlopen(request, timeout=timeout) as response:
        return json.loads(response.read().decode("utf-8"))


def call_ollama(base_url: str, model: str, prompt: str, timeout: int, temperature: float) -> str:
    payload = {
        "model": model,
        "prompt": prompt,
        "stream": False,
        "format": "json",
        "options": {"temperature": temperature},
    }
    response = post_json(base_url.rstrip("/") + "/api/generate", payload, timeout)
    return str(response.get("response", ""))


def call_openai_compatible(
    base_url: str,
    model: str,
    prompt: str,
    timeout: int,
    temperature: float,
    response_format: bool,
) -> str:
    payload: dict[str, Any] = {
        "model": model,
        "messages": [
            {
                "role": "system",
                "content": "You are a careful SAS-code evaluation judge. Return valid JSON only.",
            },
            {"role": "user", "content": prompt},
        ],
        "temperature": temperature,
    }
    if response_format:
        payload["response_format"] = {"type": "json_object"}
    response = post_json(base_url.rstrip("/") + "/chat/completions", payload, timeout)
    return str(response["choices"][0]["message"]["content"])


def call_openai_api(
    base_url: str,
    api_key: str,
    model: str,
    prompt: str,
    timeout: int,
    temperature: float,
    response_format: bool,
) -> str:
    payload: dict[str, Any] = {
        "model": model,
        "messages": [
            {
                "role": "system",
                "content": "You are a careful SAS-code evaluation judge. Return valid JSON only.",
            },
            {"role": "user", "content": prompt},
        ],
        "temperature": temperature,
    }
    if response_format:
        payload["response_format"] = {"type": "json_object"}
    headers = {"Authorization": f"Bearer {api_key}"}
    response = post_json(base_url.rstrip("/") + "/chat/completions", payload, timeout, headers=headers)
    return str(response["choices"][0]["message"]["content"])


def call_model(args: argparse.Namespace, prompt: str) -> str:
    if args.backend == "ollama":
        return call_ollama(args.base_url, args.model, prompt, args.timeout, args.temperature)

    if args.backend == "openai-api":
        api_key = os.environ.get(args.api_key_env, "").strip()
        if not api_key:
            raise RuntimeError(
                f"Missing API credential. Set {args.api_key_env} or pass --api-key-env."
            )
        return call_openai_api(
            args.base_url,
            api_key,
            args.model,
            prompt,
            args.timeout,
            args.temperature,
            not args.no_response_format,
        )

    return call_openai_compatible(
        args.base_url,
        args.model,
        prompt,
        args.timeout,
        args.temperature,
        not args.no_response_format,
    )


def parse_json_response(text: str) -> tuple[dict[str, Any] | None, str]:
    try:
        return json.loads(text), "ok"
    except json.JSONDecodeError:
        match = re.search(r"\{.*\}", text, re.S)
        if not match:
            return None, "no_json_object_found"
        try:
            return json.loads(match.group(0)), "extracted_json"
        except json.JSONDecodeError:
            return None, "json_parse_failed"


def validate_scores(parsed: dict[str, Any] | None, questions: list[str]) -> list[str]:
    errors: list[str] = []
    if not isinstance(parsed, dict):
        return ["parsed response is not an object"]
    scores = parsed.get("scores")
    if not isinstance(scores, dict):
        return ["missing scores object"]
    for question in questions:
        value = scores.get(question)
        if not isinstance(value, (int, float)):
            errors.append(f"{question} is missing or not numeric")
            continue
        if value < 0 or value > 5:
            errors.append(f"{question} is outside 0-5")
    return errors


def selected_groups(value: str) -> list[str]:
    if value == "all":
        return ["g1", "g2", "g3"]
    return [value]


def filter_records(
    records: list[dict[str, Any]],
    ids: set[int] | None,
    limit: int | None,
) -> list[dict[str, Any]]:
    filtered = [record for record in records if ids is None or int(record["global_id"]) in ids]
    if limit is not None:
        filtered = filtered[:limit]
    return filtered


def load_ids_file(path: str | None) -> set[int] | None:
    if not path:
        return None
    values: set[int] = set()
    with Path(path).open() as f:
        for line in f:
            line = line.strip()
            if not line or line.startswith("#"):
                continue
            values.add(int(line))
    return values


def write_dry_run_prompt(
    dry_run_dir: Path,
    group: str,
    record: dict[str, Any],
    prompt: str,
) -> None:
    dry_run_dir.mkdir(exist_ok=True)
    prompt_path = dry_run_dir / f"{group}_ID{record['global_id']:04d}_{record['blind_model']}.txt"
    prompt_path.write_text(prompt)
    print(f"DRY-RUN wrote {prompt_path}")


def score_record(
    args: argparse.Namespace,
    group: str,
    record: dict[str, Any],
    prompt: str,
) -> tuple[str, str, dict[str, Any] | None, str, list[str]]:
    rule_result = missing_output_rule_result(group, record) if args.apply_missing_output_rule else None
    if rule_result is not None:
        return "rule_applied_missing_output", "", rule_result, "not_called", []

    try:
        raw_response = call_model(args, prompt)
        parsed, parse_status = parse_json_response(raw_response)
        validation_errors = validate_scores(parsed, GROUP_CONFIG[group]["questions"])
        status = "ok" if not validation_errors else "invalid_scores"
    except (urllib.error.URLError, TimeoutError, KeyError, json.JSONDecodeError, RuntimeError) as exc:
        raw_response = ""
        parsed = None
        parse_status = "request_failed"
        validation_errors = [str(exc)]
        status = "request_failed"

    return status, raw_response, parsed, parse_status, validation_errors


def run(args: argparse.Namespace) -> None:
    RESULTS_DIR.mkdir(exist_ok=True)
    out_dir = RESULTS_DIR / "local_judge"
    out_dir.mkdir(exist_ok=True)

    model_slug = slug(args.model)
    output_path = Path(args.output_path) if args.output_path else out_dir / f"{args.backend}_{model_slug}_{args.group}.jsonl"
    dry_run_dir = out_dir / "dry_run_prompts"
    completed = load_completed(output_path)

    groups = selected_groups(args.group)
    ids = load_ids_file(args.ids_file)
    if ids is None and args.ids:
        ids = {int(value) for value in args.ids.split(",")}

    for group in groups:
        records = filter_records(read_jsonl(GROUP_CONFIG[group]["input"]), ids, args.limit)
        for record in records:
            key = (group, int(record["global_id"]), record["blind_model"])
            if key in completed and not args.dry_run:
                print(f"SKIP completed {group} ID={record['global_id']} {record['blind_model']}")
                continue

            prompt, truncated = render_prompt(group, record, args.max_field_chars)
            base_result = result_metadata(args, group, record, truncated)

            if args.dry_run:
                write_dry_run_prompt(dry_run_dir, group, record, prompt)
                continue

            status, raw_response, parsed, parse_status, validation_errors = score_record(args, group, record, prompt)

            append_jsonl(
                output_path,
                {
                    **base_result,
                    "status": status,
                    "raw_response": raw_response,
                    "parsed_response": parsed,
                    "parse_status": parse_status,
                    "validation_errors": validation_errors,
                },
            )
            label = "RULE" if status == "rule_applied_missing_output" else status.upper()
            print(f"{label} {group} ID={record['global_id']} {record['blind_model']}")
            if args.sleep:
                time.sleep(args.sleep)

    if not args.dry_run:
        print(f"Wrote results to {output_path}")


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--backend", choices=["ollama", "openai-compatible", "openai-api"], default="ollama")
    parser.add_argument("--base-url", default="http://localhost:11434")
    parser.add_argument("--model", required=True, help="Local model name, e.g. qwen2.5:14b or llama3.1:8b")
    parser.add_argument("--group", choices=["g1", "g2", "g3", "all"], default="all")
    parser.add_argument("--limit", type=int, help="Maximum rows per selected group")
    parser.add_argument("--ids", help="Comma-separated global IDs to run, e.g. 1,21,70")
    parser.add_argument("--ids-file", help="Path to a file with one global ID per line")
    parser.add_argument("--dry-run", action="store_true", help="Render prompts without calling a model")
    parser.add_argument("--timeout", type=int, default=300)
    parser.add_argument("--temperature", type=float, default=0.0)
    parser.add_argument("--sleep", type=float, default=0.0)
    parser.add_argument("--max-field-chars", type=int, default=60000)
    parser.add_argument("--api-key-env", default="OPENAI_API_KEY", help="Env var with the API credential")
    parser.add_argument("--output-path", help="Write JSONL results to this path instead of the default local_judge filename")
    parser.add_argument("--no-response-format", action="store_true", help="Disable response_format for OpenAI-compatible servers")
    parser.add_argument("--apply-missing-output-rule", action=argparse.BooleanOptionalAction, default=True)
    return parser.parse_args()


if __name__ == "__main__":
    try:
        run(parse_args())
    except KeyboardInterrupt:
        sys.exit("Interrupted")
