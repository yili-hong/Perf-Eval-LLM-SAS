################################################################################
## 5-analyze_FDR_sim.R
##
## The two figures in Section 4 (Simulation Studies) of the paper:
##   sec4_fdr_vs_t.pdf   : empirical FDR of BH, BY, RSW vs t   (fig:sim.fdr)
##   sec4_power_vs_t.pdf : power, and paired RSW - BH power difference, vs t
##                         (fig:sim.power)
##
## Run from 2Simulation/code/. Reads the *_raw.csv files saved by
## 4-run_parallel_sim.R in "../results/simulation results/" (one row per
## setting, replication and procedure). Figures are written to "../results/analysis results/".
################################################################################

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
})

## ---- 0. Settings ----

RES.DIR <- "../results/simulation results"   # *_raw.csv from 4-run_parallel_sim.R
OUT.DIR <- "../results/analysis results"     # figures
dir.create(OUT.DIR, showWarnings = FALSE, recursive = TRUE)

ALPHA <- 0.05
Q     <- 30            # number of hypotheses (10 criteria x 3 contrasts)

## t = 50 was also run but is not in the paper: its power is about the same
## as the FDR level, and many reps do not converge.
T.EXCLUDE <- c(50)

PROC.LEV <- c("BH", "BY", "RSW")
SCEN.LEV <- c("null", "moderate", "strong")
PROC.COL <- c(BH = "blue", BY = "green", RSW = "red")

theme_sim <- function(base = 11) {
  theme_bw(base_size = base) +
    theme(panel.grid.minor = element_blank(),
          strip.background = element_rect(fill = "grey92", colour = NA),
          strip.text       = element_text(face = "bold"),
          legend.position  = "top",
          legend.title     = element_blank(),
          axis.text.x      = element_text(size = 8))
}

save.fig <- function(p, name, w = 8, h = 4.4) {
  ggsave(file.path(OUT.DIR, paste0(name, ".pdf")), p, width = w, height = h)
  invisible(p)
}

## ---- 1. Read the raw files ----
## The runs were done in batches (t = 350 was added later), so the settings
## are spread over several files. Each (scenario, t) must be in one file only.

raw.files <- list.files(RES.DIR, pattern = "_raw\\.csv$", full.names = TRUE)
stopifnot(length(raw.files) > 0)
message("Raw files found:\n  ", paste(basename(raw.files), collapse = "\n  "))

raw <- map_dfr(raw.files, function(f) {
  d <- read_csv(f, show_col_types = FALSE)
  d$src.file <- basename(f)
  d
})

dup <- raw %>% distinct(scenario, t, src.file) %>% count(scenario, t) %>% filter(n > 1)
if (nrow(dup) > 0) {
  print(dup)
  stop("Some (scenario, t) settings are in more than one raw file. ",
       "Keep only one file per setting in ", RES.DIR, ".")
}

raw <- raw %>%
  filter(!(t %in% T.EXCLUDE)) %>%
  mutate(proc     = factor(proc, levels = PROC.LEV),
         scenario = factor(scenario, levels = SCEN.LEV))

T.SET <- sort(unique(raw$t))
message("Sample sizes: ", paste(T.SET, collapse = ", "))

## number of usable reps per (scenario, t); divide by 3 for the 3 procedures
print(with(raw, table(scenario, t)) / 3)

## ---- 2. q0 and q1 per scenario ----

q.tab <- raw %>% distinct(scenario, q1) %>% mutate(q0 = Q - q1) %>% arrange(scenario)
print(q.tab)

## ---- 3. FDR and power per (scenario, t, procedure) ----
## Error bars are mean +/- 1.96 Monte Carlo SE.

summ <- raw %>%
  group_by(scenario, t, proc) %>%
  summarise(FDR      = mean(FDP),
            FDR.se   = sd(FDP) / sqrt(n()),
            power    = mean(TPP),
            power.se = sd(TPP) / sqrt(n()),
            n.usable = n(),
            .groups  = "drop") %>%
  left_join(q.tab, by = "scenario") %>%
  mutate(fdr.bound = ALPHA * q0 / Q,
         fdr.lo    = pmax(0, FDR   - 1.96 * FDR.se),
         fdr.hi    =         FDR   + 1.96 * FDR.se,
         pow.lo    = pmax(0, power - 1.96 * power.se),
         pow.hi    = pmin(1, power + 1.96 * power.se))

print(summ %>% select(scenario, t, proc, FDR, power, n.usable), n = 300)

## ---- 4. Figure fig:sim.fdr: FDR vs t ----
## dashed line: alpha; dotted line: alpha * q0 / q

ref.lines <- summ %>% distinct(scenario, fdr.bound)

p.fdr <- ggplot(summ, aes(t, FDR, colour = proc, group = proc)) +
  geom_hline(yintercept = ALPHA, linetype = "dashed",
             colour = "grey35", linewidth = .4) +
  geom_hline(data = ref.lines, aes(yintercept = fdr.bound),
             linetype = "dotted", colour = "grey35", linewidth = .4) +
  geom_errorbar(aes(ymin = fdr.lo, ymax = fdr.hi),
                width = .03, alpha = .55, linewidth = .4) +
  geom_line(linewidth = .7) +
  geom_point(size = 2.1) +
  facet_wrap(~ scenario, nrow = 1) +
  scale_x_log10(breaks = T.SET, labels = T.SET) +
  scale_colour_manual(values = PROC.COL) +
  labs(x = "Number of tasks (t, log scale)", y = "FDR",
       caption = expression(paste("dashed: ", alpha, " = 0.05;   dotted: ",
                                  alpha * q[0] / q))) +
  theme_sim()
save.fig(p.fdr, "sec4_fdr_vs_t")

## ---- 5. Paired RSW - BH power difference ----
## All three procedures use the same bootstrap draws in a rep, so we
## compare RSW and BH rep by rep. This gives a much smaller SE than
## comparing the averages. Only scenarios with q1 > 0 have power.

paired.tab <- raw %>%
  filter(q1 > 0, proc %in% c("BH", "RSW")) %>%
  select(scenario, t, rep, proc, TPP) %>%
  pivot_wider(names_from = proc, values_from = TPP) %>%
  mutate(diff = RSW - BH) %>%
  group_by(scenario, t) %>%
  summarise(mean.diff = mean(diff),
            se.diff   = sd(diff) / sqrt(n()),
            .groups   = "drop")

print(paired.tab, n = 100)

## ---- 6. Figure fig:sim.power: power (top row) and paired RSW - BH difference (bottom) ----

PANEL.LEV <- c("Average power", "Paired difference, RSW - BH")

comb.dat <- bind_rows(
  summ %>%
    filter(q1 > 0) %>%
    transmute(scenario, t, series = as.character(proc),
              y = power, lo = pow.lo, hi = pow.hi,
              panel = PANEL.LEV[1]),
  paired.tab %>%
    transmute(scenario, t, series = "RSW - BH",
              y  = mean.diff,
              lo = mean.diff - 1.96 * se.diff,
              hi = mean.diff + 1.96 * se.diff,
              panel = PANEL.LEV[2])
) %>%
  mutate(series = factor(series, levels = c(PROC.LEV, "RSW - BH")),
         panel  = factor(panel,  levels = PANEL.LEV))

## zero line in the bottom row only
zero.line <- data.frame(panel = factor(PANEL.LEV[2], levels = PANEL.LEV),
                        yint  = 0)

p.pow <- ggplot(comb.dat, aes(t, y, colour = series, group = series)) +
  geom_hline(data = zero.line, aes(yintercept = yint),
             colour = "grey35", linewidth = .4, linetype = "dashed") +
  geom_errorbar(aes(ymin = lo, ymax = hi),
                width = .03, alpha = .55, linewidth = .4) +
  geom_line(data = subset(comb.dat, panel == PANEL.LEV[1]),   # power row only
            linewidth = .7) +
  geom_point(size = 2) +
  facet_grid(panel ~ scenario, scales = "free_y", switch = "y") +
  scale_x_log10(breaks = T.SET, labels = T.SET) +
  scale_colour_manual(values = c(PROC.COL, "RSW - BH" = "purple")) +
  labs(x = "Number of tasks (t, log scale)", y = NULL) +
  theme_sim() +
  theme(strip.placement      = "outside",
        strip.background.y   = element_blank(),
        strip.text.y.left    = element_text(angle = 90, face = "plain"))
save.fig(p.pow, "sec4_power_vs_t", w = 9, h = 6.5)
