#!/usr/bin/env bash
set -euo pipefail

## Launch the FDR simulation on a Linux server (takes days at full size).
##   nohup bash fdr_sim_run.sh &
## Results go to "../results/simulation results/", the log to ../logs/.
## Functions.r and criterion_ratings_all.csv are read from 1Data_Analysis/.

CODE_DIR="$(cd "$(dirname "$0")" && pwd)"   # 2Simulation/code
DATA_DIR="${CODE_DIR}/../../1Data_Analysis"
OUT_DIR="${CODE_DIR}/../results/simulation results"
LOG_DIR="${CODE_DIR}/../logs"
mkdir -p "${LOG_DIR}" "${OUT_DIR}"
cd "${CODE_DIR}"

JOB_ID="${SLURM_JOB_ID:-$(date +%Y%m%d_%H%M%S)}"
LOG="${LOG_DIR}/run_parallel_${JOB_ID}.log"
exec > >(tee -a "${LOG}") 2>&1

# one thread per worker, so the workers do not compete for cores
export OMP_NUM_THREADS=1 MKL_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 \
       VECLIB_MAXIMUM_THREADS=1 NUMEXPR_NUM_THREADS=1

# number of workers: 32 or the number of cores, whichever is smaller
CPUS="$(getconf _NPROCESSORS_ONLN)"
WORKERS=$(( CPUS < 32 ? CPUS : 32 ))
echo "[INFO] started $(date)  HOST=$(hostname)  WORKERS=${WORKERS}  JOB_ID=${JOB_ID}"

# check that the input files are here
for f in "${DATA_DIR}/Functions.r" "${DATA_DIR}/criterion_ratings_all.csv" \
         1-LMM_simdata_generation.R 2-LMM_simulation.r 3-Sim_Montecarlo.R \
         4-run_parallel_sim.R; do
  [ -f "${f}" ] || { echo "[ERROR] missing ${f}"; exit 1; }
done

# line-buffered output if stdbuf is available
RUN=""
command -v stdbuf >/dev/null 2>&1 && RUN="stdbuf -oL -eL"

${RUN} Rscript --vanilla 4-run_parallel_sim.R \
  workers="${WORKERS}" \
  outdir="${OUT_DIR}" \
  N_rep=200 \
  B=500 \
  B_sd=100 \
  scenarios="null,moderate,strong" \
  t_set="100,200,350,500" \
  seed=321 \
  prefix="FDR_sim_${JOB_ID}"

echo "[INFO] finished $(date)"
