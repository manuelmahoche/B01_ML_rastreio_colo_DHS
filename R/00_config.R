# =============================================================================
# Projeto 07 | Predição do não rastreio do câncer do colo do útero (DHS, ASS)
# 00_config.R | caminhos, pacotes e parâmetros de análise
# -----------------------------------------------------------------------------
# Este é o único arquivo que precisa ser editado para rodar o projeto em outra
# máquina. Todos os demais scripts leem os objetos definidos aqui.
# =============================================================================

# ---- 1. Caminhos -------------------------------------------------------------
# Pasta com os Parquet do DHS (subpastas IR/ e AR/). Use barras normais (/).
# O primeiro caminho que existir é usado; acrescente o seu se for diferente.
CANDIDATOS_PARQUET <- c(
  Sys.getenv("P07_DIR_PARQUET"),
  file.path(here::here(), "data-raw", "Parquet_DHS")
)
CANDIDATOS_PARQUET <- path.expand(CANDIDATOS_PARQUET[nzchar(CANDIDATOS_PARQUET)])
DIR_PARQUET <- CANDIDATOS_PARQUET[dir.exists(file.path(CANDIDATOS_PARQUET, "IR"))][1]
if (is.na(DIR_PARQUET)) {
  stop("Pasta Parquet_DHS (com a subpasta IR/) não encontrada. Edite CANDIDATOS_PARQUET em 00_config.R.",
       call. = FALSE)
}

# Raiz do projeto: localizada pelo arquivo .Rproj (pacote here).
DIR_PROJ <- here::here()

DIR_DATA    <- file.path(DIR_PROJ, "data")
DIR_DERIV   <- file.path(DIR_DATA, "derivados")
DIR_EXT     <- file.path(DIR_DATA, "externos")
DIR_CODE    <- file.path(DIR_PROJ, "R")
DIR_OUT     <- file.path(DIR_PROJ, "output")
DIR_TAB     <- file.path(DIR_OUT, "tabelas")
DIR_FIG     <- file.path(DIR_OUT, "figuras")
DIR_MOD     <- file.path(DIR_OUT, "modelos")
DIR_LOG     <- file.path(DIR_OUT, "logs")
DIR_DOCS    <- file.path(DIR_PROJ, "4.docs")

for (d in c(DIR_DERIV, DIR_EXT, DIR_TAB, DIR_FIG, DIR_MOD, DIR_LOG)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# ---- 2. Pacotes --------------------------------------------------------------
# Obrigatórios: sem eles o pipeline não roda.
PKG_OBRIG <- c("arrow", "dplyr", "tidyr", "purrr", "tibble", "stringr",
               "survey", "glmnet", "ranger", "metafor", "mgcv",
               "ggplot2", "writexl", "here", "ragg", "systemfonts")
# Opcionais: o modelo correspondente é pulado (com aviso) se faltar.
PKG_OPC <- c("xgboost", "lightgbm", "lme4", "patchwork", "srvyr")

faltando <- PKG_OBRIG[!vapply(PKG_OBRIG, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltando)) {
  stop("Instale antes de continuar: install.packages(c(\"",
       paste(faltando, collapse = "\", \""), "\"))", call. = FALSE)
}
TEM <- vapply(PKG_OPC, requireNamespace, logical(1), quietly = TRUE)

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(purrr); library(tibble)
  library(stringr); library(ggplot2)
})
options(survey.lonely.psu = "adjust", dplyr.summarise.inform = FALSE)

# ---- 3. População e desfecho -------------------------------------------------
IDADE_MIN_PRINCIPAL <- 30   # OMS: início do rastreio na população geral
IDADE_MAX           <- 49
IDADE_MIN_EXTRAIDA  <- 25   # extraímos 25-49 para a análise de sensibilidade
# Variáveis que carregam a pergunta "já foi testada para câncer do colo".
# v484b é a variável padrão da DHS-8; chd27 vem do módulo de doenças crônicas
# (Lesoto 2023-24 e Mali 2023-24 só têm chd27 preenchida).
VARS_DESFECHO <- c("v484b", "chd27")
FASE_MINIMA   <- 8          # só inquéritos DHS-8 (v000 termina em "8")

# ---- 4. Validação e modelagem ------------------------------------------------
SEMENTE            <- 20261022
CV_PARTICOES       <- 5      # validação cruzada externa (agrupada por conglomerado)
CV_REPETICOES      <- 3      # protocolo: 5; 3 reduz o tempo pela metade
CV_INTERNA         <- 3      # partições internas (mínimo 3, exigência do cv.glmnet)
N_THREADS          <- max(1, parallel::detectCores() - 1)

MODELOS <- c("glmnet", "ranger", "xgboost", "lightgbm", "parcimonioso")
MODELOS <- MODELOS[!(MODELOS == "xgboost"  & !TEM["xgboost"]) &
                   !(MODELOS == "lightgbm" & !TEM["lightgbm"])]

# Grades de hiperparâmetros (pequenas de propósito; amplie se houver tempo).
GRADE_GLMNET  <- c(0, 0.5, 1)                                    # alpha
GRADE_RANGER  <- expand.grid(mtry_frac = c(0.2, 0.4), min.node.size = c(50, 200))
GRADE_XGB     <- expand.grid(max_depth = c(3, 5), eta = 0.05,
                             min_child_weight = 20, subsample = 0.8,
                             colsample_bytree = 0.8)
GRADE_LGB     <- expand.grid(num_leaves = c(15, 31), learning_rate = 0.05,
                             min_data_in_leaf = 100, feature_fraction = 0.8,
                             bagging_fraction = 0.8)
RANGER_ARVORES <- 500
BOOST_MAX_ITER <- 2000       # com parada antecipada (50 iterações sem melhora)

# Modelo parcimonioso: seleção por estabilidade (LASSO em amostras bootstrap)
PARC_BOOT     <- 500
PARC_N_VARS   <- 8

# ---- 5. Incerteza, decisão e equidade ---------------------------------------
BOOT_IC        <- 1000       # bootstrap de conglomerados para IC 95% (CV interna)
BOOT_PAIS      <- 200        # bootstrap por país para EP da metanálise
MIN_RASTREADAS <- 100        # abaixo disso a AUROC do país é relatada com ressalva
LIMIARES_DCA   <- seq(0.50, 0.95, by = 0.01)  # faixa provisória; definir com gestores
TOP_CAPTURA    <- c(0.10, 0.20, 0.30)

# ---- 6. Pesos ---------------------------------------------------------------
# "populacional": v005 calibrado, em cada país, ao total de mulheres de 30-49 anos
#                 (WPP 2024, na data do inquérito). Exige o arquivo criado pelo
#                 03a_populacao_wpp.R.
# "igual_pais"  : cada país com a mesma soma de pesos.
ESQUEMA_PESO_PRINCIPAL <- "populacional"
ARQ_POP <- file.path(DIR_EXT, "populacao_mulheres_wpp2024.csv")

# ---- Modo de teste rápido -----------------------------------------------------
# Sys.setenv(P07_MODO = "teste") antes de rodar: mesmas etapas, grades e
# bootstraps mínimos. Serve só para checar se o código roda de ponta a ponta.
if (identical(Sys.getenv("P07_MODO"), "teste")) {
  CV_PARTICOES <- 3; CV_REPETICOES <- 1; CV_INTERNA <- 3
  BOOT_IC <- 50; BOOT_PAIS <- 30; PARC_BOOT <- 30
  RANGER_ARVORES <- 150; BOOST_MAX_ITER <- 300
  GRADE_GLMNET <- 1; GRADE_RANGER <- GRADE_RANGER[1, , drop = FALSE]
  GRADE_XGB <- GRADE_XGB[1, , drop = FALSE]; GRADE_LGB <- GRADE_LGB[1, , drop = FALSE]
  message(">>> MODO TESTE: resultados não servem para inferência.")
}

# ---- 7. Funções do projeto ---------------------------------------------------
for (f in list.files(file.path(DIR_CODE, "funcoes"), pattern = "\\.R$", full.names = TRUE)) {
  source(f, encoding = "UTF-8")
}

set.seed(SEMENTE)
