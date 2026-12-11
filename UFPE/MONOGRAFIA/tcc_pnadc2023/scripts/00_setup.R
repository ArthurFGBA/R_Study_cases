# =============================================================================
# 00_setup.R — pacotes e configuração
# =============================================================================

cran <- c("dplyr", "tidyr", "tibble", "readr", "purrr",
          "PNADcIBGE", "survey", "nnet", "VGAM", "broom")

for (p in cran) {
  if (!requireNamespace(p, quietly = TRUE)) try(install.packages(p), silent = TRUE)
}

# PNADcIBGE só é usado no script 01 (download). Os scripts 02 a 05 rodam sem
# ele — inclusive sobre a base sintética de teste.
if (!requireNamespace("PNADcIBGE", quietly = TRUE)) {
  message("PNADcIBGE indisponível: o script 01 (download) não vai rodar.")
}

# svyVGAM: logit multinomial COM desenho amostral complexo. É o caminho
# correto para a Etapa 1. Se não instalar, o script 04 usa a alternativa
# de logits binários via svyglm e avisa.
if (!requireNamespace("svyVGAM", quietly = TRUE)) {
  try(install.packages("svyVGAM"), silent = TRUE)
}

suppressMessages({
  library(dplyr); library(tidyr); library(tibble); library(survey)
})

options(scipen = 999, survey.lonely.psu = "adjust")

source("R/config.R")
source("R/utils.R")
