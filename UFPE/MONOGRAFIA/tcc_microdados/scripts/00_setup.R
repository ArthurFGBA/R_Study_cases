# =============================================================================
# 00_setup.R
# Instala e carrega os pacotes necessários para todo o projeto.
# Rode este script uma única vez (ou sempre que trocar de máquina).
# =============================================================================

pacotes <- c(
  "PNADcIBGE",     # download/leitura da PNAD Contínua (mantido pelo IBGE)
  "survey",        # desenho amostral complexo (pesos, estratos, PSU)
  "srvyr",         # interface tidyverse para o pacote survey
  "dplyr",
  "tidyr",
  "purrr",
  "readr",
  "stringr",
  "nnet",          # regressão logística multinomial (multinom)
  "plm",           # dados em painel
  "broom",         # tidy() para exportar resultados de modelos
  "devtools"       # necessário para instalar pacotes do GitHub (microdadosBrasil)
)

instalar_se_faltar <- function(p) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}

invisible(lapply(pacotes, instalar_se_faltar))

# microdadosBrasil não está no CRAN — instala do GitHub.
# Lida com a leitura de PNAD legada (2004-2015) e PNAD Contínua em formato
# largo (fixed-width), sem precisar tratar o dicionário na mão.
if (!requireNamespace("microdadosBrasil", quietly = TRUE)) {
  devtools::install_github("lucasmation/microdadosBrasil")
}

invisible(lapply(pacotes, library, character.only = TRUE))
library(microdadosBrasil)

message("Setup concluído. Pacotes carregados.")
