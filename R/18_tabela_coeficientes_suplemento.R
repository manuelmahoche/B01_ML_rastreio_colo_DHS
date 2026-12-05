# =============================================================================
# 18_tabela_coeficientes_suplemento.R | tabela de coeficientes para o suplemento
# -----------------------------------------------------------------------------
# Monta, a partir das saidas JA produzidas pelo 09_interpretacao.R, uma tabela
# com o intercepto e os coeficientes do modelo final (elastic net) e do modelo
# parcimonioso (8 preditores), em ingles, para o leitor aplicar/recalibrar o
# modelo localmente (TRIPOD+AI). Gera xlsx e csv em output/tabelas.
# Pre-requisito: rodar antes o 09_interpretacao.R.
# =============================================================================
source(here::here("R", "00_config.R"))

arq_gl <- file.path(DIR_TAB, "09_glmnet_coeficientes.csv")
arq_pc <- file.path(DIR_TAB, "09_parcimonioso_or.csv")
if (!file.exists(arq_gl) || !file.exists(arq_pc)) {
  stop("Rode antes o 09_interpretacao.R (faltam 09_glmnet_coeficientes.csv e/ou 09_parcimonioso_or.csv).",
       call. = FALSE)
}

# Rotulos em ingles (manuscrito e em ingles; ROTULOS do projeto estao em portugues)
ENG <- c(
  "(Intercept)" = "(Intercept)",
  idade = "Age", escolaridade = "Education", estado_civil = "Marital status",
  paridade = "Parity", trabalha = "Employment", riqueza = "Wealth quintile",
  residencia = "Residence", chefe_mulher = "Female household head",
  seguro_saude = "Health insurance", prob_permissao = "Barrier: permission",
  prob_dinheiro = "Barrier: money", prob_distancia = "Barrier: distance",
  prob_sozinha = "Barrier: going alone", visitou_us = "Facility visit (past year)",
  contracepcao = "Contraception", testou_hiv = "Previous HIV testing",
  midia_semanal = "Weekly media exposure", internet_12m = "Internet use (past year)",
  celular = "Mobile phone ownership", decide_saude = "Decides on own health",
  gravida = "Currently pregnant", pn_ult_nasc = "Antenatal care, last birth",
  parto_inst = "Institutional delivery, last birth",
  cg_secundaria = "Cluster: % secondary or higher", cg_rico = "Cluster: % wealth Q4-Q5",
  cg_visitou_us = "Cluster: % facility visit")
eng <- function(v) ifelse(v %in% names(ENG), ENG[v], v)
nivel <- function(termo) ifelse(grepl("__", termo), sub("^.*__", "", termo), "")

# ---- Elastic net (coeficientes penalizados; sem IC por serem penalizados) ----
gl <- read.csv(arq_gl, stringsAsFactors = FALSE)
gl_tab <- gl |>
  mutate(variable = eng(variavel_origem(termo)),
         level = nivel(termo),
         coefficient_log_odds = round(coef, 4),
         OR = round(or, 3)) |>
  select(variable, level, term = termo, coefficient_log_odds, OR)

# ---- Parcimonioso (8 preditores; OR com IC 95% robusto por conglomerado) -----
pc <- read.csv(arq_pc, stringsAsFactors = FALSE)
pc_tab <- pc |>
  mutate(variable = eng(variavel_origem(termo)),
         level = nivel(termo),
         OR = round(or, 3),
         CI95 = sprintf("%.2f-%.2f", ic_inf, ic_sup)) |>
  select(variable, level, term = termo, OR, CI95)

writexl::write_xlsx(
  list(`Elastic net` = gl_tab, `Parsimonious (8 predictors)` = pc_tab),
  file.path(DIR_TAB, "18_coeficientes_modelo_final_suplemento.xlsx"))
write.csv(gl_tab, file.path(DIR_TAB, "18_coeficientes_elasticnet.csv"), row.names = FALSE)
write.csv(pc_tab, file.path(DIR_TAB, "18_coeficientes_parcimonioso.csv"), row.names = FALSE)

cat("\nTabela de coeficientes gravada em:\n  ",
    file.path(DIR_TAB, "18_coeficientes_modelo_final_suplemento.xlsx"), "\n")
cat("Elastic net: ", nrow(gl_tab), " termos nao nulos; intercepto incluido.\n", sep = "")
cat("Parcimonioso: ", nrow(pc_tab), " termos.\n", sep = "")
