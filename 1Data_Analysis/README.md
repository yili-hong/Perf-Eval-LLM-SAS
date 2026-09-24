# Data analysis

This directory contains the rating data and the R and Python scripts for the
main data analysis.

## Data

`group1_rating.csv`, `group2_rating.csv`, and `group3_rating.csv` contain the
individual ratings. `ID` is the task ID, `Model` is the LLM label, and `Rater`
is the rater ID. The criterion columns are mapped to the paper's questions as
follows:

| Columns | Questions |
| --- | --- |
| `C1_1`--`C1_5` | Q1--Q5 |
| `C2_1`--`C2_2` | Q6--Q7 |
| `C3_1`--`C3_3` | Q8--Q10 |

The other CSV files in this directory are derived data used by the analysis.
The main derived files are recreated by the scripts below. To recreate
`individual_ratings_all.csv`, uncomment its line in `1-Data_plots.r`. The file
`crit.lmm.boot.obj.5000` contains the saved bootstrap results used by the LMM
analysis.

## Code

- `Functions.r` contains the data-processing, plotting, LMM, bootstrap, and
  multiple-testing functions.
- `1-Data_plots.r` reads the three rating files and writes
  `criterion_ratings_all.csv`, `ind_mean.csv`, and `ind_sd.csv`. It also
  creates the plots for Figure 3, Figure 4, and Supplementary Figures 1 and 2.
- `2-Radar_plot.py` reads `ind_mean.csv` and `ind_sd.csv` and writes
  `mean_radar_ind.pdf` (Figure 5) and `sd_radar_ind.pdf` (Figure 6).
- `3-LMM_analysis.r` fits the criterion-level LMM, reads the saved bootstrap
  object, and prints the tables used for the LMM results. It also computes the
  rater variability analysis.
- `3a-linux.boot.run.r` reruns the bootstrap and writes
  `crit.lmm.boot.obj.5000`. This is the long-running step.

## Running the scripts

Run the scripts from this directory because their input and output paths are
relative to the current working directory.

```bash
cd Perf-Eval-LLM-SAS/1Data_Analysis
Rscript 1-Data_plots.r
python3 2-Radar_plot.py
Rscript 3-LMM_analysis.r
```

The R plotting functions are intended to be run in an interactive R session
when the plots need to be viewed or saved. The Python script saves the two
radar plots directly as PDF files.

To recreate the saved bootstrap object, run:

```bash
Rscript 3a-linux.boot.run.r
```

This runs 5,000 outer bootstrap repetitions and 500 inner repetitions, and may
take a substantial amount of time.

## R packages

The R scripts use `ggplot2`, `fmsb`, `RColorBrewer`, `scales`, `lme4`, and
`xtable`. The radar plot script uses `pandas`, `numpy`, `matplotlib`,
`seaborn`, and `fpdf`.
