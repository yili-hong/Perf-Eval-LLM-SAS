# Data Dictionary

This file describes the main analysis files in this repository.

## `data/index.csv`

Provenance index with one row per task/model response.

- `global_id`: task ID, 1-207.
- `bundle`: randomized bundle, `X`, `Y`, or `Z`.
- `author`: task author code.
- `local_id`: task ID within the bundle.
- `pd_dir`: source task directory.
- `blind_model`: blinded model label, `ModelA`, `ModelB`, or `ModelC`.
- `true_model`: true generating model label.
- `*_path`: source file paths used to build the judge inputs. The shared index
  uses `${RANDOMIZED_ROOT}` as the source-root placeholder.
- `has_candidate_lst`, `has_candidate_pdf`, `has_candidate_output`: output availability flags.

This file is useful for rebuilding inputs. The path columns are provenance
fields and are not needed for the manuscript metrics.

## `data/judge_inputs_g*.jsonl`

Group-specific model inputs. Each JSONL row contains:

- task metadata: `global_id`, `bundle`, `author`, `local_id`, `blind_model`,
  `true_model`, output availability flags.
- `judge_condition`: prompt/rubric condition.
- `target_questions`: criteria scored for the group.
- `prompt_inputs`: evidence provided to the judge.

Group-specific evidence:

- `g1`: task description, reference SAS code, candidate SAS code.
- `g2`: Group 1 evidence plus candidate SAS log.
- `g3`: Group 2 evidence plus reference and candidate output.

## `results/local_judge/*.jsonl`

Raw judge responses. Each row is one group-level judge record.

- `status`: `ok`, `rule_applied_missing_output`, `request_failed`, or `invalid_scores`.
- `parsed_response.scores`: criterion scores on the 0-5 scale.
- `parsed_response.rationale`: short criterion-level rationale.
- `truncated_fields`: whether long prompt fields were shortened before sending.

## `results/summary_extraction_fixed/*.csv`

Derived analysis tables.

- `run_summary.csv`: one-row run status summary.
- `group_run_status.csv`: completion and rule-application counts by group.
- `judge_scores_long.csv`: criterion-level judge scores.
- `human_scores_long.csv`: criterion-level mean human scores.
- `human_judge_merged.csv`: judge and human scores merged with error metrics.
- `metrics_overall.csv`: overall MAE, accuracy, bias, RMSE, and correlation.
- `metrics_by_group.csv`: same metrics by rubric group.
- `metrics_by_criterion.csv`: same metrics by Q1-Q10.
- `radar_accuracy.csv`: criterion-level accuracy values used in the radar plot.

## `results/bootstrap_analysis/cell_discrepancies.csv`

One row per task, model, and criterion (6,210 rows), used as the source for the
judge-deviation versus human-rating-SD scatter plot.

- `ID`, `Model`, `Criterion`, `group`: task, generating model, criterion, and
  criterion group.
- `human_1`, `human_2`, `human_3`: the three human scores, sorted by rater ID
  within each criterion. These columns refer to R1--R3 for Group 1, R4--R6
  for Group 2, and R7--R9 for Group 3.
- `judge_score`: the judge score, including rule-assigned zeros.

The plot calculates the human mean and sample SD from the three human-score
columns and plots the absolute judge-minus-human-mean difference against that
SD. Other columns in this CSV are not used by the plotting script.

## Main Metrics

- `error = judge_score - human_mean`
- `absolute_error = abs(error)`
- `percentage_error = absolute_error / 5 * 100`
- `accuracy = 100 - percentage_error`
- Bias is the mean signed error.
- Correlation is Pearson correlation between judge scores and mean human scores.
