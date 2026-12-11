# =============================================================================
# teste_recuperacao.R
#
# Verifica que o pipeline recupera os sinais do processo gerador da base
# sintética. É o teste que distingue "o código roda" de "o código está certo".
#
#   Rscript testes/teste_recuperacao.R
#
# Rode depois de qualquer alteração nos scripts 02 a 05.
# =============================================================================

suppressMessages({library(dplyr); library(survey); library(nnet)})

falhas <- 0
checar <- function(cond, msg) {
  cat(if (isTRUE(cond)) "  [ok]    " else "  [FALHA] ", msg, "\n", sep = "")
  if (!isTRUE(cond)) falhas <<- falhas + 1
}

source("testes/gerar_base_sintetica.R")
source("R/config.R")
source("R/utils.R")

# Sem recorte: é onde a variação de renda é maior e o sinal mais limpo.
# Via variável de ambiente, porque 02_preparar.R dá source em config.R e
# sobrescreveria uma atribuição feita aqui.
Sys.setenv(TCC_RECORTE = "todos", TCC_VAR_RENDA_OUTRAS = "V5002")
source("scripts/02_preparar.R")

dom <- readRDS(file.path(DIR_TRATADOS, "domicilios.rds"))
pes <- readRDS(file.path(DIR_TRATADOS, "pessoas.rds"))

cat("\n1. Integridade das bases\n")
checar(anyDuplicated(dom$id_domicilio) == 0, "uma linha por domicílio")
checar(all(dom$ebia %in% 0:3), "EBIA na escala 0-3")
checar(all(dom$n_moradores == dom$n_criancas + dom$n_adultos),
       "n_criancas + n_adultos fecha com n_moradores")
checar(nrow(pes) < sum(dom$n_moradores),
       "base de pessoas restrita a adultos de 14 a 65")
checar(all(pes$id_domicilio %in% dom$id_domicilio),
       "todo adulto pertence a um domicílio da base")

cat("\n2. Recuperação do processo gerador — Etapa 1\n")
m <- multinom(ebia_f ~ renda_trabalho_pc + escolaridade + n_criancas + n_adultos,
              data = dom, trace = FALSE)
b <- coef(m)
grave <- b["IA grave", ]

checar(grave[["renda_trabalho_pc"]] < 0,
       sprintf("renda tem sinal negativo (%.4f)", grave[["renda_trabalho_pc"]]))
checar(grave[["escolaridade"]] < 0,
       sprintf("escolaridade tem sinal negativo (%.4f)", grave[["escolaridade"]]))
checar(grave[["n_criancas"]] > 0,
       sprintf("crianças tem sinal positivo (%.4f)", grave[["n_criancas"]]))

# O efeito deve crescer com a gravidade: é o que justifica o multinomial
# em vez de um logit binário de "tem ou não tem insegurança alimentar".
checar(abs(b["IA grave", "renda_trabalho_pc"]) >
         abs(b["IA leve", "renda_trabalho_pc"]),
       "efeito da renda cresce da IA leve para a IA grave")

cat("\n3. Recuperação do processo gerador — Etapa 2\n")
des <- svydesign(ids = ~upa, strata = ~estrato, weights = ~peso,
                 data = pes %>% mutate(
                   ocupado  = as.integer(ocupacao == 1),
                   informal = if_else(ocupacao == 1,
                                      as.integer(posicao %in% c(2, 5, 9)),
                                      NA_integer_)),
                 nest = TRUE)
ocup <- subset(des, ocupado == 1)

mi <- svyglm(informal ~ ebia_f + idade + sexo + escolaridade,
             design = ocup, family = quasibinomial())
mh <- svyglm(horas ~ ebia_f + idade + sexo + escolaridade,
             design = ocup, family = gaussian())

ci <- coef(mi)[["ebia_fIA grave"]]
ch <- coef(mh)[["ebia_fIA grave"]]
checar(ci > 0, sprintf("IA grave associada a MAIS informalidade (%.3f)", ci))
checar(ch < 0, sprintf("IA grave associada a MENOS horas (%.3f)", ch))

cat("\n4. Efeito do recorte de baixa renda sobre o gradiente de renda\n")
# Nota metodológica: restringir a amostra a domicílios de baixa renda corta
# a variação da própria variável de interesse. O coeficiente de renda fica
# necessariamente menor em magnitude. Isso não é erro — é consequência do
# recorte, e precisa estar na seção de limitações da monografia.
Sys.setenv(TCC_RECORTE = "meio_sm")
source("scripts/02_preparar.R")
dom_r <- readRDS(file.path(DIR_TRATADOS, "domicilios.rds"))
m_r <- multinom(ebia_f ~ renda_trabalho_pc + escolaridade + n_criancas + n_adultos,
                data = dom_r, trace = FALSE)

amplo  <- abs(b["IA grave", "renda_trabalho_pc"])
restr  <- abs(coef(m_r)["IA grave", "renda_trabalho_pc"])
cat(sprintf("  amostra completa: %.5f | com recorte: %.5f (%.0f%% do amplo)\n",
            amplo, restr, 100 * restr / amplo))
checar(coef(m_r)["IA grave", "renda_trabalho_pc"] < 0,
       "sinal da renda se mantém negativo sob o recorte")

cat("\n==================================\n")
if (falhas == 0) {
  cat("TODOS OS TESTES PASSARAM\n")
} else {
  cat(falhas, "TESTE(S) FALHARAM\n"); quit(status = 1)
}
