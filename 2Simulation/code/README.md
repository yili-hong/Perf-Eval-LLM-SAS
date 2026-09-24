# Simulation code (Section 4: Simulation Studies)

This folder has the code for the simulation study that compares the BH, BY, and RSW procedures for FDR control. Model fitting, the bootstrap, and the BH / BY / RSW tests use the functions in `Functions.r`, which is in the `1Data_Analysis` folder.

## Folder layout

```
Perf-Eval-LLM-SAS/
├── 1Data_Analysis/
│   ├── Functions.r               # LMM fit, bootstrap, BH / BY / RSW (shared with the data analysis)
│   └── criterion_ratings_all.csv # real rating data (created by 1-Data_plots.r)
└── 2Simulation/
    ├── code/                     # this folder; run all scripts from here
    └── results/
        ├── simulation results/   # saved simulation output (*_raw.csv), used to make the figures
        └── analysis results/     # figures, created by 5-analyze_FDR_sim.R
```

## Files

| File | What it does |
|---|---|
| `1-LMM_simdata_generation.R` | Functions to simulate rating data from the fitted LMM, with the adjustment for truncation to [0, 5]. |
| `2-LMM_simulation.r` | Fits the LMM to the real data and defines the true betas for each scenario, the true contrast values, and the scoring of one replication (FDP, TPP). |
| `3-Sim_Montecarlo.R` | One replication: simulate data, fit the LMM, bootstrap, apply BH / BY / RSW, and score. |
| `4-run_parallel_sim.R` | Runs all settings and replications in parallel and saves `<prefix>_raw.csv`. |
| `fdr_sim_run.sh` | Shell script that launches `4-run_parallel_sim.R` with the settings used in the paper. |
| `5-analyze_FDR_sim.R` | Makes the two figures in Section 4 from the saved `*_raw.csv` files. |

Scripts 1 to 3 only define functions and objects. They are sourced by script 4.

## Reproducing the figures (a few seconds)

The simulation output is saved in `results/simulation results/`, so the figures can be remade without rerunning the simulation:

```
cd 2Simulation/code
Rscript 5-analyze_FDR_sim.R
```

This writes to `results/analysis results/`:

| Output | Figure in the paper |
|---|---|
| `sec4_fdr_vs_t.pdf` | Empirical FDR vs. number of tasks (`fig:sim.fdr`) |
| `sec4_power_vs_t.pdf` | Average power and paired RSW - BH power difference (`fig:sim.power`) |

The saved files are:

| File | Scenario | t |
|---|---|---|
| `FDR_sim_20260802_null_raw.csv` | null | 50, 100, 200, 500 |
| `FDR_sim_20260728_moderate_raw.csv` | moderate | 50, 100, 200, 500 |
| `FDR_sim_20260802_strong_raw.csv` | strong | 50, 100, 200, 500 |
| `FDR_sim_20260816_null_t350_raw.csv` | null | 350 |
| `FDR_sim_20260816_moderate_t350_raw.csv` | moderate | 350 |
| `FDR_sim_20260816_strong_t350_raw.csv` | strong | 350 |

Each row is one (setting, replication, procedure) with the columns `V`, `R`, `S`, `q1`, `FDP`, and `TPP`. Replications in which an LMM fit did not converge were dropped, so some settings have fewer than 200 replications. The t = 50 runs are in the files but are left out of the paper (see `T.EXCLUDE` in script 5).

## Rerunning the simulation (takes several days)

1. Make sure `1Data_Analysis/criterion_ratings_all.csv` exists (it is created by `1Data_Analysis/1-Data_plots.r`).
2. On a Linux server, from `2Simulation/code`, run `nohup bash fdr_sim_run.sh &`.
   Results go to `results/simulation results/` and the log to `2Simulation/logs/`.
   For a quick test, change the arguments in `fdr_sim_run.sh` to `N_rep=2 B=5 B_sd=5`.
3. Run `Rscript 5-analyze_FDR_sim.R`. Each (scenario, t) must be in only one `*_raw.csv` file in `results/simulation results/`; the script stops otherwise.

## Settings used in the paper

- Scenarios: null (q0 = 30), moderate (delta = 0.3), and strong (delta = 1.0). In the moderate and strong scenarios, criteria 2, 6, and 8 have nonzero effects (q1 = 9, q0 = 21).
- Number of tasks: t = 100, 200, 350, 500.
- 200 replications per setting, B = 500 outer and B.sd = 100 inner bootstrap resamples, alpha = 0.05, seed = 321.

The seed of each replication is `seed + 1000 * s + r`, where `s` is the row of the settings grid (`expand.grid(t = t_set, scenario = scenarios)`) and `r` is the replication number. So the numbers depend on how the runs are split. The saved files were made with six runs, each with `seed=321`:

- `scenarios=null t_set=50,100,200,500`, and the same for `moderate` and for `strong`;
- `scenarios=null t_set=350`, and the same for `moderate` and for `strong`.

To get exactly the same numbers, use these splits instead of the single run in `fdr_sim_run.sh`.

## R packages

lme4 and parallel (simulation); ggplot2, dplyr, tidyr, readr, and purrr (figures). `Functions.r` also loads ggplot2, fmsb, RColorBrewer, scales, and grid.
