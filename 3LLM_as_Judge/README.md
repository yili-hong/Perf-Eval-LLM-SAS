# LLM-as-a-Judge analysis

This directory contains the prompts, judge inputs, raw judge results, and
summary tables for the LLM-as-a-Judge analysis of the SAS programming tasks.
The included run uses `gpt-5.4-mini` to score the same ten criteria used by the
human raters.

## Directory layout

- `data/`: provenance index, judge inputs, and validation summaries.
- `prompts/`: the three group-specific scoring rubrics.
- `scripts/`: scripts for rebuilding inputs, running the judge, and summarizing
  results.
- `results/local_judge/`: raw JSONL judge results.
- `results/summary_extraction_fixed/`: summary tables and the accuracy radar
  plot.

## Scoring groups

- Group 1 scores Q1--Q5 for code correctness and readability.
- Group 2 scores Q6--Q7 for executability.
- Group 3 scores Q8--Q10 for output correctness and quality.

The judge receives the task description, reference SAS code, candidate SAS
code, and the available log or output files for the relevant group. Candidate
model names and local source paths are removed from the judge evidence. When a
candidate has no output, the existing analysis applies the missing-output rule:
the Group 2 and Group 3 scores are set to zero without calling the judge.

## Included results

The main included run is:

`results/local_judge/openai-api_gpt-5.4-mini_full207_clean_extraction_fixed.jsonl`

The corresponding summary files are in
`results/summary_extraction_fixed/`:

- `metrics_overall.csv`
- `metrics_by_group.csv`
- `metrics_by_criterion.csv`
- `human_judge_merged.csv`
- `radar_accuracy.csv`
- `radar_accuracy.pdf`

The remaining CSV files in that directory contain the long-format scores and
run-status summaries used to produce these results. `DATA_DICTIONARY.md`
describes the fields in the main data and result files.

## Reproduce the summary tables

Run from this directory:

```bash
python3 scripts/summarize_judge_results.py
```

This reads the included raw judge result and the human-score data and writes
the summary CSV files and radar plot to
`results/summary_extraction_fixed/`.

## Rebuild judge inputs

The included JSONL inputs can be rebuilt from the source SAS rating files. The
source directories are not part of this folder, so provide their locations
explicitly:

```bash
python3 scripts/build_index.py \
  --randomized-root /path/to/randomized_sas_outputs \
  --human-rating-root /path/to/human_rating_files

export RANDOMIZED_ROOT=/path/to/randomized_sas_outputs
python3 scripts/build_judge_inputs.py
```

`build_judge_inputs.py` uses `pdftotext` when an `.lst` output is unavailable
but a PDF output is present. The included `data/index.csv` uses
`${RANDOMIZED_ROOT}` as a placeholder in its source paths.

## Run the judge again

Running the judge again requires an OpenAI-compatible endpoint and an API key.
The runner can resume an existing JSONL file and skips existing
`(group, global_id, blind_model)` records.

```bash
python3 scripts/run_local_judge.py \
  --backend openai-api \
  --base-url https://api.openai.com/v1 \
  --model gpt-5.4-mini \
  --group all \
  --output-path results/local_judge/openai-api_gpt-5.4-mini_full207_clean_extraction_fixed.jsonl
```

Install the Python packages listed in `requirements.txt` before running the
scripts. Rebuilding the index and judge inputs also requires access to the
source SAS output directories and `pdftotext`.
