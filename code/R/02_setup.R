# Step 2. Setup shared by the whole paper: packages, folders, options and the ARC chart and table style. Sourced first by the paper
# (report_musculoskeletal_EN.qmd). All paths are relative to the analysis folder (Quarto and RStudio run the chunks of a document in the folder
# of the document). Reads R/arc_style.R; writes nothing except the empty output folders.

# ---- packages: stop with the install call if one is missing ---------------------------------------------------------
.pkgs <- c("bit64", "data.table", "svglite", "dplyr", "tidyr", "stringr", "forcats", "ggplot2", "scales", "patchwork", "ggrepel", "sf",
           "knitr", "writexl", "jsonlite")
.miss <- .pkgs[!vapply(.pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(.miss)) stop("Install first: install.packages(c(", toString(dQuote(.miss, FALSE)), "))")
invisible(lapply(c("bit64", "svglite", "dplyr", "tidyr", "stringr", "forcats", "ggplot2", "scales", "patchwork"),
                 function(p) suppressPackageStartupMessages(library(p, character.only = TRUE))))

# ---- options and folders ------------------------------------------------------------------------------------------------
options(scipen = 999, OutDec = ".", knitr.kable.NA = "-")
OUT_DIR <- "outputs"                              # tables (csv), the workbook and the register of numbers
dir.create(file.path(OUT_DIR, "tables"), recursive = TRUE, showWarnings = FALSE)
if (!file.exists("musculoskeletal_jkn_aggregates.rds") || !dir.exists(file.path("data", "frozen", "engine_2026-09-05")))
  stop("Missing musculoskeletal_jkn_aggregates.rds or data/frozen/engine_2026-09-05/ in the analysis folder (see README.md).")
if (!file.exists(file.path("data", "raw", "msk_fkrtl_claims.csv.gz")))
  stop("Missing data/raw/msk_fkrtl_claims.csv.gz: the comorbidity and cost tables need the raw hospital claims (R/00_extract.R, README.md section 2).")

# ---- ARC house style: theme_arc() for charts, centre palette by name, figures drawn at the width they are shown ---------
source("R/arc_style.R")
arc_fig_width(8)
