# =============================================================================
# r00_tarefas.R | definição de uma tarefa (um ajuste) e execução paralela
# Replica o corpo de rodar_cv() e rodar_loco() de funcoes/f_pipeline.R, com as
# mesmas funções, partições e sementes; muda só o agendamento (futures) e há
# gravação de cada ajuste em cache, para retomar se a execução for interrompida.
# =============================================================================
carregar_ambiente <- function(raiz, threads) {
  if (exists(".AMB_OK", envir = globalenv())) return(invisible())
  setwd(raiz)
  suppressMessages(source(file.path(raiz, "R", "00_config.R"), local = globalenv()))
  assign("N_THREADS", threads, envir = globalenv())
  source(file.path(raiz, "R", "revisao", "r00_tarefas.R"), local = globalenv())
  data.table_threads <- NULL
  base <- arrow::read_parquet(file.path(DIR_DERIV, "base_analitica_pesos.parquet"))
  assign("AN", base_analitica(base, "primario"), envir = globalenv())
  assign("PREDS", preditores_para("primario"), envir = globalenv())
  assign(".AMB_OK", TRUE, envir = globalenv())
}

# Dados e preditores de cada cenário
dados_cenario <- function(cen) {
  d <- AN
  if (cen == "sem_CD") d <- droplevels(filter(d, pais != "CD")) |> mutate(w_treino = w_treino / mean(w_treino))
  d
}
# preditores de contacto com os serviços de saúde, medidos na mesma entrevista (podem ser posteriores ao rastreio)
PRED_CONTACTO <- c("testou_hiv", "visitou_us", "cg_visitou_us", "contracepcao", "pn_ult_nasc", "parto_inst")
preds_cenario <- function(cen) switch(cen,
  sem_cluster = intersect(PREDS, PRED_INDIVIDUAIS),
  sem_hiv = setdiff(PREDS, "testou_hiv"),
  sem_contacto = setdiff(PREDS, PRED_CONTACTO),
  PREDS)

# Análise 1(b): variáveis de conglomerado do TESTE calculadas só com o TREINO.
# Com partições agrupadas por conglomerado, um conglomerado de teste não tem
# nenhuma mulher no treino; o único valor que o treino pode fornecer é a média
# ponderada do treino no mesmo país (validação cruzada) ou, se o país não está
# no treino (validação entre países), a média ponderada de todo o treino.
cluster_so_treino <- function(tr, te) {
  for (v in PRED_CONGLOMERADO) {
    geral <- weighted.mean(tr[[v]], tr$w_treino, na.rm = TRUE)
    por_pais <- tapply(seq_len(nrow(tr)), droplevels(tr$pais), function(i) weighted.mean(tr[[v]][i], tr$w_treino[i], na.rm = TRUE))
    m <- por_pais[as.character(te$pais)]
    te[[v]] <- ifelse(is.na(m), geral, as.numeric(m))
  }
  te
}

executar <- function(t, raiz, threads) {
  carregar_ambiente(raiz, threads)
  arq <- file.path(DIR_MOD, "cache", paste0(t$id, ".rds"))
  if (file.exists(arq)) return(arq)
  t0 <- Sys.time()
  an <- dados_cenario(t$cenario); preds <- preds_cenario(t$cenario)
  preds_parc <- intersect(preds, PRED_INDIVIDUAIS)
  if (!is.null(t$cv_interna)) assign("CV_INTERNA", t$cv_interna, envir = globalenv()) else assign("CV_INTERNA", 3L, envir = globalenv())
  if (t$tipo == "cv") {
    # gerador explícito: as partições têm de ser as mesmas em processos paralelos e no processo principal
    RNGkind("L'Ecuyer-CMRG")
    fold <- folds_grupo(an$conglom, CV_PARTICOES, semente = SEMENTE + t$r)
    i_te <- which(fold == t$k); tr <- an[fold != t$k, ]; te <- an[fold == t$k, ]
    semente <- SEMENTE + 100 * t$r + t$k
  } else {
    i_te <- which(an$pais == t$pais); tr <- filter(an, pais != t$pais); te <- an[i_te, ]
    semente <- SEMENTE
  }
  if (t$cenario == "cluster_treino") te <- cluster_so_treino(tr, te)
  tr$w_treino_fold <- tr$w_treino / mean(tr$w_treino)
  obj <- ajustar_modelo(t$modelo, tr, if (t$modelo == "parcimonioso") preds_parc else preds,
                        peso = "w_treino_fold", semente = semente, boot_parc = min(PARC_BOOT, 100))
  p <- prever(obj, te)
  pred <- tibble(cenario = t$cenario, validacao = t$tipo, modelo = t$modelo,
                 repeticao = if (t$tipo == "cv") t$r else NA_integer_,
                 particao = if (t$tipo == "cv") t$k else NA_integer_,
                 pais_fora = if (t$tipo == "loco") t$pais else NA_character_,
                 linha = i_te, p = as.numeric(p))
  hiper <- tibble(cenario = t$cenario, validacao = t$tipo, modelo = t$modelo,
                  repeticao = pred$repeticao[1], particao = pred$particao[1], pais_fora = pred$pais_fora[1],
                  parametro = names(obj$hiper), valor = as.numeric(obj$hiper))
  saveRDS(list(pred = pred, hiper = hiper, seg = as.numeric(difftime(Sys.time(), t0, units = "secs"))), arq)
  arq
}

tarefas_cv <- function(cenario, modelos, reps = 1:CV_REPETICOES, cv_interna = NULL, k = 1:CV_PARTICOES) {
  g <- expand.grid(k = k, r = reps, modelo = modelos, stringsAsFactors = FALSE)
  lapply(seq_len(nrow(g)), function(i) list(tipo = "cv", cenario = cenario, modelo = g$modelo[i], r = g$r[i], k = g$k[i],
    cv_interna = cv_interna, id = paste("cv", cenario, g$modelo[i], g$r[i], g$k[i], sep = "_")))
}
tarefas_loco <- function(cenario, modelos, paises) {
  g <- expand.grid(pais = paises, modelo = modelos, stringsAsFactors = FALSE)
  lapply(seq_len(nrow(g)), function(i) list(tipo = "loco", cenario = cenario, modelo = g$modelo[i], pais = g$pais[i],
    id = paste("loco", cenario, g$modelo[i], g$pais[i], sep = "_")))
}
