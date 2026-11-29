#!/usr/bin/env bash
# Reproduce every number in analysis/diagnosis-2026-11.md. Run from the nfl-drivers root.
# Needs: data/cache/ (results.rds from 2026-10-20, schedules_*.rds, pbp_*.rds), forecast-lab's
# local QB-001 run output, and a forecast-lab checkout at be84e38 for the live tables:
#   git clone https://github.com/noah-olivieri/forecast-lab.git /tmp/fl && git -C /tmp/fl checkout be84e38
#   FL_DIR=/tmp/fl bash analysis/run_all.sh
# Total runtime about 2 minutes. Nothing outside analysis/output/ is written.
set -euo pipefail
: "${FL_DIR:?set FL_DIR to a forecast-lab checkout (main at be84e38)}"
mkdir -p analysis/output
Rscript analysis/01_backtest_tables.R      > analysis/output/01_backtest.log 2>&1
Rscript analysis/02_calibration.R          > analysis/output/02_calibration.log 2>&1
FL_DIR="$FL_DIR" Rscript analysis/03_live.R > analysis/output/03_live.log 2>&1
Rscript analysis/04_misses.R               > analysis/output/04_misses.log 2>&1
Rscript analysis/05_lookahead_mutation.R   > analysis/output/05_lookahead.log 2>&1
echo "done; outputs in analysis/output/"
