# LLM-as-a-Judge analysis

This directory contains the prompts, judge inputs, raw judge results, and
summary tables for the LLM-as-a-Judge analysis of the SAS programming tasks.
The included run uses `gpt-5.4-mini` to score the same ten criteria used by the
human raters.

## Directory layout

- `data/`: provenance index, judge inputs, and validation summaries.
- `prompts/`: the three group-specific scoring rubrics.
- `scripts/`: scripts for rebuilding inputs, running the judge, summarizing
  results, and generating the scatter plot.
- `results/local_judge/`: raw JSONL judge results.
- `results/summary_extraction_fixed/`: summary tables and the accuracy radar
  plot.
- `results/bootstrap_analysis/cell_discrepancies.csv`: cell-level human and
  judge scores used by the judge-deviation scatter plot.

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

The remaining CSV files in that directory contain the long-format scores and
run-status summaries used to produce these results. `DATA_DICTIONARY.md`
describes the fields in the main data and result files. Running the summary
script also generates `llm_judge_radar_accuracy.pdf` in that directory.

## Reproduce the summary tables

Run from this directory:

```bash
python3 scripts/summarize_judge_results.py
```

This reads the included raw judge result and the human-score data and writes
the summary CSV files and radar plot to
`results/summary_extraction_fixed/`.

## Scatterplot of judge deviation and human rating SD

Run from this directory:

```bash
python3 scripts/plot_judge_deviation.py
```

This reads the included `results/bootstrap_analysis/cell_discrepancies.csv`.
The directory name is retained for compatibility with the plotting script;
reproducing this figure does not require a bootstrap analysis.
For each task, model, and criterion, the horizontal axis is the sample SD of
the three human ratings (denominator 2). The vertical axis is the absolute
difference between the judge score and the mean of those three ratings.
Each of the ten panels contains 621 observations (207 tasks × 3 models).
Criteria are plotted separately, without averaging across questions.
All saved scores are included, including judge scores set to zero by the
missing-output rule. Darker points result from overlapping observations;
the plot does not estimate a frequency scale or use jitter.

The script saves `judge_deviation_vs_human_sd.pdf` in `results/rater_discrepancy/`.
Use `--output-dir /path/to/folder` to save it elsewhere. Figure size, point
size, color, transparency, and font size can be changed near the top of the
script. This step uses the saved scores and does not run a bootstrap or call
the judge API.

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

## Resume or rerun the judge

Running the judge again requires an OpenAI-compatible endpoint and an API key.
The runner resumes an existing JSONL file and skips existing
`(group, global_id, blind_model)` records. To start a fresh run, use a new
output path.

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
