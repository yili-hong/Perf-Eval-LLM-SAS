# Performance Evaluation of LLM-Generated SAS Code

This repository includes the data, analysis code, simulation code, and
LLM-as-a-Judge results for a study of large language model (LLM) performance
in statistical programming with SAS.

## Background

LLMs can generate SAS code from a statistical problem description and the
associated data information. Code that looks reasonable, however, may still
contain data or model errors, fail to run, or produce output that does not
answer the requested question. The paper therefore considers several aspects
of generated SAS code, rather than relying on execution alone.

The study draws on a benchmark of 207 statistical analysis tasks built from 65
datasets. The tasks cover common analyses from areas such as biology,
medicine, engineering, and the social sciences. Each task has a problem
description, dataset information, and human-verified reference SAS code. The
benchmark was used to examine GPT-3.5, GPT-4.0, and Llama-3.1 70B, which were
selected at the time of data collection in fall 2023.

Each generated solution was reviewed by human raters using ten criteria on a
0--5 scale. The criteria are organized into three groups:

- **Code correctness and readability (Q1--Q5):** data and model structure,
  variable and dataset correctness, model and output statements, readability,
  and code conciseness.
- **Executability (Q6--Q7):** variable or dataset errors and other errors or
  warnings in the SAS log.
- **Output correctness and quality (Q8--Q10):** output correctness,
  relevance and conciseness, and output redundancy.

The human rating data are analyzed with linear mixed models that consider the
dependence associated with tasks and raters. The analysis also includes a
bootstrap procedure and multiple-comparison procedures for comparing models
across criteria. A simulation study examines the behavior of the comparison
procedures under several settings. Finally, the human ratings provide a
reference for assessing an LLM-as-a-Judge system based on GPT-5.4-mini.

## At a glance

- **Tasks:** 207 statistical analysis tasks with problem descriptions,
  dataset information, and human-verified SAS code.
- **Human evaluation:** nine raters reviewed the generated code using ten
  criteria covering code quality, executability, and output quality.
- **Models in the human study:** GPT-3.5, GPT-4.0, and Llama-3.1 70B.
- **Statistical analysis:** linear mixed models, bootstrap inference, and
  multiple-comparison procedures for the human rating data.
- **Simulation study:** assessment of the BH, BY, and RSW procedures under
  null and non-null settings as the number of tasks changes.
- **Automated evaluation:** comparison of GPT-5.4-mini judge scores with
  criterion-level average human scores, plus a plot comparing judge deviation
  with variability among human ratings.

## Main folders

### Part 1 — [`1Data_Analysis`](1Data_Analysis)

- **Purpose:** analyze the human ratings from the main study.
- **Includes:** rating data, linear mixed-model code, bootstrap results, and
  functions for model comparisons and rater-variability analysis.
- **Outputs:** total-, group-, and criterion-level summaries and figures for
  the three models, together with the analysis of rater variability.

### Part 2 — [`2Simulation`](2Simulation)

- **Purpose:** examine the multiple-comparison procedures used in the paper.
- **Methods:** rating data generated under the fitted mixed-model structure
  and comparisons of BH, BY, and RSW under null, moderate-effect, and
  strong-effect settings.
- **Outputs:** saved simulation results and the two figures used to examine
  false discovery rate control and statistical power as the number of tasks
  changes.

### Part 3 — [`3LLM_as_Judge`](3LLM_as_Judge)

- **Purpose:** examine agreement between automated judge scores and average
  human scores, and visualize judge deviation relative to human-rating
  variability.
- **Judge setup:** GPT-5.4-mini uses the task, reference SAS code, candidate
  code, and relevant logs or output, together with the same ten-criterion
  rubric used in the human evaluation. The comparison uses criterion-level
  human averages as a reference.
- **Includes:** prompts, prepared inputs, raw judge responses, summary tables,
  radar plots, and the judge-deviation versus human-rating-SD scatter plot.

The repository is intended to document the analyses and preserve the main
inputs and results used in the paper. The original SAS task and output
directories used to rebuild the LLM-as-a-Judge inputs are not included here;
the Part 3 README describes the paths that are needed for that step.

More specific instructions are provided in
[`1Data_Analysis/README.md`](1Data_Analysis/README.md),
[`2Simulation/code/README.md`](2Simulation/code/README.md), and
[`3LLM_as_Judge/README.md`](3LLM_as_Judge/README.md).
