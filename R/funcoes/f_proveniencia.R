# =============================================================================
# f_proveniencia.R | registro de proveniência (data lineage) das saídas
# Para cada tabela, figura, modelo e base derivada, o 15_manifesto.R grava um
# .txt com: script gerador, dados de entrada (com tamanho e hash), população,
# pesos, parâmetros, dimensões e colunas, hash do arquivo e como refazer.
# O registro abaixo (PROV) é a única parte a manter à mão ao criar uma etapa nova.
# =============================================================================

BASE_PESOS <- "data/derivados/base_analitica_pesos.parquet"
POP_ALVO   <- "Mulheres de 30 a 49 anos com resposta válida (sim/não) à pergunta de rastreio do colo do útero; inclui 25 a 49 anos só na análise de sensibilidade."
PARAMS_CV  <- c("SEMENTE", "CV_PARTICOES", "CV_REPETICOES", "CV_INTERNA", "MODELOS", "BOOT_IC",
                "RANGER_ARVORES", "BOOST_MAX_ITER", "PARC_BOOT", "PARC_N_VARS", "N_THREADS")

PROV <- list(
  "01" = list(script = "01_inventario.R",
    entradas = "EXT:IR/*.parquet",
    populacao = "Todas as mulheres de 15 a 49 anos de cada arquivo IR da pasta DHS. Elegível: fase DHS-8 e resposta válida em v484b ou chd27 entre 30 e 49 anos; entra o inquérito mais recente de cada país.",
    pesos = "v005/1e6, só para a prevalência bruta do inventário.",
    parametros = c("FASE_MINIMA", "IDADE_MIN_PRINCIPAL", "IDADE_MAX")),
  "02a" = list(script = "02a_preparo_bancos.R",
    entradas = c("output/tabelas/01_inventario_inqueritos.csv", "EXT:IR/(inquéritos incluídos)"),
    populacao = "Todas as mulheres de 15 a 49 anos dos inquéritos incluídos; variáveis lidas como texto (rótulo + código).",
    pesos = "Nenhum.", parametros = character()),
  "02" = list(script = "02_extracao_harmonizacao.R",
    entradas = c("output/tabelas/01_inventario_inqueritos.csv", "data/derivados/bancos_pais/", "EXT:AR/(HIV, quando existe)"),
    populacao = "Mulheres de 25 a 49 anos dos inquéritos incluídos, com peso amostral v005 > 0 (casos com v005 = 0 são excluídos e contados no fluxograma).",
    pesos = "w_dhs = v005/1e6 (válido só dentro de cada país).",
    parametros = c("IDADE_MIN_EXTRAIDA", "IDADE_MIN_PRINCIPAL", "IDADE_MAX")),
  "03" = list(script = "03_pesos.R",
    entradas = c("data/derivados/base_analitica.parquet", "output/tabelas/01_inventario_inqueritos.csv",
                 "data/derivados/bancos_pais/ (v008, data da entrevista)", "data/externos/populacao_mulheres_wpp2024.csv"),
    populacao = "Mulheres de 25 a 49 anos; calibração feita na população-alvo (30 a 49 anos com resposta válida).",
    pesos = "w_pop = v005 calibrado, em cada país, ao total de mulheres de 30 a 49 anos do WPP 2024 na data mediana das entrevistas; w_igual_pais; w_treino (esquema principal, média 1 na população-alvo); w_nenhum = 1.",
    parametros = c("ESQUEMA_PESO_PRINCIPAL")),
  "04" = list(script = "04_descritiva.R",
    entradas = c(BASE_PESOS, "data/derivados/esquema_peso_usado.txt", "output/tabelas/02_fluxograma_selecao.csv"),
    populacao = POP_ALVO,
    pesos = "Dentro do país: w_dhs. Agregado e comparação entre países: w_treino. Estimativas com desenho amostral (estrato e conglomerado, aninhados por país). n é contagem bruta; % é ponderada.",
    parametros = c("IDADE_MIN_PRINCIPAL", "ESQUEMA_PESO_PRINCIPAL")),
  "05" = list(script = "05_tamanho_amostra.R", entradas = BASE_PESOS, populacao = POP_ALVO,
    pesos = "w_treino (prevalência ponderada).", parametros = c("MIN_RASTREADAS")),
  "06" = list(script = "06_validacao_interna.R", entradas = BASE_PESOS, populacao = POP_ALVO,
    pesos = "Treino: w_treino reescalonado por partição. Avaliação: w_treino. Partições agrupadas por conglomerado.",
    parametros = PARAMS_CV),
  "07" = list(script = "07_validacao_paises.R", entradas = BASE_PESOS, populacao = POP_ALVO,
    pesos = "Treino: w_treino (países restantes). Medidas por país: w_dhs. Um país fora de cada vez (LOCO).",
    parametros = c(PARAMS_CV, "BOOT_PAIS", "MIN_RASTREADAS")),
  "08" = list(script = "08_decisao_equidade.R",
    entradas = c(BASE_PESOS, "output/modelos/06_previsoes_cv.parquet", "output/modelos/07_previsoes_loco.parquet"),
    populacao = POP_ALVO, pesos = "Agregado: w_treino. Por país: w_dhs.",
    parametros = c("LIMIARES_DCA", "TOP_CAPTURA", "BOOT_IC", "SEMENTE")),
  "09" = list(script = "09_interpretacao.R",
    entradas = c(BASE_PESOS, "output/tabelas/06_cv_shap_por_particao.csv"), populacao = POP_ALVO,
    pesos = "Ajuste: w_treino. SHAP: média ponderada por w_dhs numa amostra de até 600 mulheres por país.",
    parametros = c("SEMENTE", "PARC_BOOT", "PARC_N_VARS", "MODELOS")),
  "10" = list(script = "10_sensibilidade.R", entradas = BASE_PESOS, populacao = paste(POP_ALVO, "Cenários: 25-49 anos, pesos alternativos, sem país, casos completos etc."),
    pesos = "Varia por cenário (w_treino, w_igual_pais, w_nenhum).", parametros = PARAMS_CV),
  "11" = list(script = "11_desfecho_secundario.R", entradas = BASE_PESOS,
    populacao = "Desfecho secundário (oportunidade perdida): mulheres de 30 a 49 anos com resposta válida que visitaram unidade de saúde nos 12 meses anteriores (v394 = sim).",
    pesos = "Como em 06 e 07.", parametros = PARAMS_CV),
  "12" = list(script = "12_tabelas_finais.R", entradas = "output/tabelas/*.csv",
    populacao = "Não se aplica: reúne as tabelas CSV numa planilha.", pesos = "Não se aplica.", parametros = character()),
  "14" = list(script = "14_figuras.R", entradas = "output/tabelas/*.csv e output/modelos/*.parquet (ver entradas de cada figura)",
    populacao = "Herdada das tabelas de origem.", pesos = "Herdados das tabelas de origem.", parametros = character()),
  "03a" = list(script = "03a_populacao_wpp.R", entradas = "WEB:UN WPP 2024, PopulationByAge5GroupSex_Medium (população feminina por grupo etário de 5 anos)",
    populacao = "Mulheres de 15-49, 25-49 e 30-49 anos por país e ano (1º de julho), 2015-2025.", pesos = "Não se aplica.", parametros = character())
)

# Entradas específicas de cada figura (as demais usam as entradas do script)
PROV_FIG <- list(
  Fig1_fluxo_participantes = c("01_inventario_inqueritos.csv", "02_fluxograma_selecao.csv", "04_prevalencia_nunca_rastreio_pais.csv"),
  Fig2_prevalencia_pais = c("04_prevalencia_nunca_rastreio_pais.csv", "04_prevalencia_metanalise.csv"),
  Fig3_prevalencia_subgrupos = c("04_bivariada_categoricas.csv", "04_prevalencia_nunca_rastreio_pais.csv"),
  Fig4_gradiente_riqueza_pais = "04_prevalencia_pais_subgrupo.csv",
  Fig5_desigualdades_pais = "04_desigualdades_pais.csv",
  Fig6_calibracao_cv = "../modelos/06_previsoes_cv.parquet",
  Fig7_floresta_auroc_loco = c("07_loco_medidas_por_pais.csv", "07_loco_metanalise.csv"),
  FigS_floresta_inclinacao_loco = c("07_loco_medidas_por_pais.csv", "07_loco_metanalise.csv"),
  FigS_floresta_oe_loco = c("07_loco_medidas_por_pais.csv", "07_loco_metanalise.csv"),
  Fig8_curva_decisao = "08_curva_decisao_loco.csv",
  Fig9_equidade_auroc = "08_equidade_subgrupos.csv",
  Fig10_shap_importancia = "09_shap_importancia_global.csv",
  FigS_shap_dependencia_numericas = "../modelos/09_shap_amostra.parquet",
  FigS_shap_dependencia_categoricas = "../modelos/09_shap_amostra.parquet",
  FigS_ausentes_preditores = "04_ausentes_preditores.csv",
  FigS_associacao_preditores = "04_associacao_preditores.csv")

# Nomes antigos (cópias gravadas pelo 14_figuras.R) -> figura de origem
PROV_LEGADO <- c("04_prevalencia_nunca_rastreio_pais" = "Fig2_prevalencia_pais", "04_prevalencia_subgrupos" = "Fig3_prevalencia_subgrupos",
                 "04_gradiente_riqueza_pais" = "Fig4_gradiente_riqueza_pais", "06_calibracao_cv" = "Fig6_calibracao_cv",
                 "07_floresta_auroc_loco" = "Fig7_floresta_auroc_loco", "08_curva_decisao" = "Fig8_curva_decisao",
                 "08_equidade_auroc" = "Fig9_equidade_auroc", "09_shap_importancia" = "Fig10_shap_importancia",
                 "04_ausentes_preditores" = "FigS_ausentes_preditores", "04_associacao_preditores" = "FigS_associacao_preditores")

# Script gerador de um arquivo de saída
chave_script <- function(rel) {
  nome <- basename(rel); base <- sub("\\.[^.]+$", "", nome)
  # nomes legados só valem para figuras (PNG/PDF): uma tabela .csv com o mesmo nome-base é saída do script numerado
  if (grepl("^Fig", nome) || (base %in% names(PROV_LEGADO) && grepl("\\.(png|pdf)$", nome)) || grepl("\\.(png|pdf)$", nome)) return("14")
  if (grepl("\\.xlsx$", nome)) return("12")
  if (grepl("^1\\.data/derivados/bancos_pais", rel)) return("02a")
  if (nome %in% c("base_analitica.parquet")) return("02")
  if (nome %in% c("base_analitica_pesos.parquet", "esquema_peso_usado.txt")) return("03")
  if (grepl("^1\\.data/externos", rel)) return("03a")
  if (grepl("^02a_", nome)) return("02a")
  sub("^([0-9]{2}).*$", "\\1", nome)
}

descricao_cabecalho <- function(script) {
  arq <- file.path(DIR_CODE, script)
  if (!file.exists(arq)) return("")
  l <- readLines(arq, n = 30, warn = FALSE, encoding = "UTF-8")
  l <- l[grepl("^#", l) & !grepl("^# =+$", l)]
  paste(sub("^#\\s?", "", l[seq_len(min(length(l), 8))]), collapse = "\n    ")
}

resolve_entrada <- function(e) {
  if (grepl("^EXT:", e)) return(list(rotulo = paste0("[DHS externo] ", file.path(DIR_PARQUET, sub("^EXT:", "", e))), arq = NA))
  if (grepl("^WEB:", e)) return(list(rotulo = paste0("[web] ", sub("^WEB:", "", e)), arq = NA))
  arq <- file.path(DIR_PROJ, e)
  list(rotulo = e, arq = if (file.exists(arq) && !dir.exists(arq)) arq else NA)
}

descreve_arquivo <- function(arq) {
  if (is.na(arq)) return("")
  info <- file.info(arq)
  dim_txt <- tryCatch({
    if (grepl("\\.parquet$", arq)) {
      ds <- arrow::open_dataset(arq); sprintf("%s linhas x %d colunas", format(nrow(ds), big.mark = " "), length(names(ds)))
    } else if (grepl("\\.csv$", arq)) {
      d <- read.csv(arq, check.names = FALSE); sprintf("%s linhas x %d colunas", format(nrow(d), big.mark = " "), ncol(d))
    } else ""
  }, error = function(e) "")
  sprintf("%s | %s | md5 %s | modificado %s", dim_txt, format(structure(info$size, class = "object_size"), units = "auto"),
          unname(tools::md5sum(arq)), format(info$mtime, "%Y-%m-%d %H:%M"))
}

fmt_param <- function(nm) {
  v <- get0(nm, envir = globalenv(), ifnotfound = NULL)
  if (is.null(v)) return(sprintf("%s = (não definido)", nm))
  if (is.data.frame(v)) v <- paste0("grade com ", nrow(v), " combinações")
  else if (is.numeric(v) && length(v) > 6) v <- sprintf("de %s a %s (%d valores)", min(v), max(v), length(v))
  sprintf("%s = %s", nm, paste(v, collapse = ", "))
}

colunas_arquivo <- function(arq) {
  tryCatch({
    if (grepl("\\.parquet$", arq)) { s <- arrow::open_dataset(arq)$schema; paste0(names(s), " <", vapply(s$fields, function(f) f$type$ToString(), ""), ">") }
    else if (grepl("\\.csv$", arq)) { d <- read.csv(arq, check.names = FALSE, nrows = 200); paste0(names(d), " <", vapply(d, function(x) class(x)[1], ""), ">") }
    else character()
  }, error = function(e) character())
}
