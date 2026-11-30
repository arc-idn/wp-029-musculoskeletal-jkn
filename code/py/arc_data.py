"""NCD-R-01: prepare the tables the report reads. Called by the first chunk of report_musculoskeletal_depth.qmd.

Runs R/10_effective_tables.R (base R plus the bit64 package), which copies the frozen aggregate tables of the engine run of
5 September 2026 to outputs/, corrects the four tables described in that script, and, when data/raw/msk_fkrtl_claims.csv.gz
exists, recomputes comorbidity and spending from the raw claims on FKL48. Returns outputs/basis.json as a dict.
Stops with the script's own message if it fails, so a report is never drawn from stale outputs.
"""
import json
import shutil
import subprocess
from pathlib import Path


def prepare():
    rscript = shutil.which("Rscript")
    if not rscript:
        raise RuntimeError("Rscript was not found on the PATH. Install R (4.x) with the package bit64 "
                           "(install.packages('bit64')); the engine of this report is written in R.")
    run = subprocess.run([rscript, "R/10_effective_tables.R"], capture_output=True, text=True)
    if run.returncode != 0:
        raise RuntimeError(f"R/10_effective_tables.R failed:\n{run.stdout[-2000:]}\n{run.stderr[-2000:]}")
    return json.loads(Path("outputs/basis.json").read_text())
