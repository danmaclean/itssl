# data-raw/potato.R
#
# Generates the bundled potato plant-pathology teaching datasets in data/.
# The underlying tables are real, published experiments, obtained via the
# `agridat` package; we re-shape them with beginner-friendly column names and
# document the primary sources in R/data.R. Re-run with:
#
#   source("data-raw/potato.R")
#
# (requires `agridat` to be installed).

library(agridat)

# ---- potato_scab : potato scab vs sulfur dressing -------------------------
# Cochran & Cox (1957) Experimental Designs, 2nd ed. A completely randomised
# field experiment: sulfur applied in autumn or spring at three rates, plus an
# untreated control, scored for the percentage of tuber surface with scab.
data(cochran.crd, package = "agridat")
trt <- as.character(cochran.crd$trt)
sulfur <- rep(0L, length(trt))                       # control ("O") stays 0
sulfur[trt != "O"] <- as.integer(gsub("[FS]", "", trt[trt != "O"]))
potato_scab <- data.frame(
  infection = cochran.crd$inf,                       # % tuber surface with scab
  sulfur    = sulfur,                                # dose: 0, 3, 6, 12
  season    = factor(ifelse(trt == "O", "none",
                     ifelse(startsWith(trt, "F"), "fall", "spring")),
                     levels = c("none", "fall", "spring")),
  treatment = factor(trt),                           # original treatment code
  row       = cochran.crd$row,
  col       = cochran.crd$col,
  stringsAsFactors = FALSE
)

# ---- potato_nematode : cyst-nematode resistance ---------------------------
# van Eeuwijk (1995); Arntzen & van Eeuwijk (1992). The number of potato cyst
# nematode cysts forming on 11 potato genotypes when challenged with each of 5
# nematode populations -- a genotype x population (resistance x virulence) grid.
data(vaneeuwijk.nematodes, package = "agridat")
potato_nematode <- data.frame(
  genotype   = factor(vaneeuwijk.nematodes$gen),
  population = factor(vaneeuwijk.nematodes$pop),
  cysts      = vaneeuwijk.nematodes$y,
  stringsAsFactors = FALSE
)

# ---- potato_blight : late blight outbreaks vs weather ---------------------
# Johnson, Alldredge & Vakoch (1996). For 25 years at Prosser, Washington,
# whether a late-blight outbreak occurred, alongside spring/summer rain and
# May precipitation -- a classic logistic-regression forecasting example.
data(johnson.blight, package = "agridat")
potato_blight <- data.frame(
  year        = johnson.blight$year,
  blight      = johnson.blight$blight,        # 1 = outbreak, 0 = none
  rain_spring = johnson.blight$rain.am,       # rainy days in April + May
  rain_summer = johnson.blight$rain.ja,       # rainy days in July + August
  precip_may  = johnson.blight$precip.m,      # May precip (mm, days > 5C)
  area        = johnson.blight$area,          # area affected (hectares)
  stringsAsFactors = FALSE
)

# ---- write to data/ -------------------------------------------------------
dir.create("data", showWarnings = FALSE)
save(potato_scab,     file = "data/potato_scab.rda",     version = 3)
save(potato_nematode, file = "data/potato_nematode.rda", version = 3)
save(potato_blight,   file = "data/potato_blight.rda",   version = 3)

message("Wrote potato_scab (", nrow(potato_scab), "), ",
        "potato_nematode (", nrow(potato_nematode), "), ",
        "potato_blight (", nrow(potato_blight), ") to data/")
