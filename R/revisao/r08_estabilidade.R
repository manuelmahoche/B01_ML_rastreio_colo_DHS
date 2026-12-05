# r08_estabilidade.R | análise 8: estabilidade do SHAP (200 bootstraps) e do Boruta (100)
# Bootstrap de conglomerados estratificado por país. XGBoost reajustado em cada amostra
# (profundidade fixa na do modelo final; nº de árvores reestimado). SHAP calculado nas
# MESMAS mulheres do artigo (até 600 por país, semente do projeto) e com o MESMO peso
# do artigo (w_dhs = v005/1e6); w_treino é dado como sensibilidade.
# Boruta: motor LightGBM (ganho somado por variável; 31 folhas, taxa 0,1, 150 árvores,
# peso w_treino), 23 preditores individuais, até 200 execuções.
RAIZ <- here::here()
suppressMessages({ library(future); library(furrr) })
WORKERS <- as.integer(Sys.getenv("R_WORKERS", "3")); B_SHAP <- 200; B_BORUTA <- 100
PARTE <- Sys.getenv("R8_PARTE", "shap")

prepara <- function(raiz) {
  setwd(raiz)
  if (!exists("AN", envir = globalenv())) {
    suppressMessages(source(file.path(raiz, "R", "00_config.R"))); source(file.path(raiz, "R", "revisao", "r00_resumo.R"), local = FALSE)
    assign("AN", dados_de("principal"), envir = globalenv()); assign("PREDS", preditores_para("primario"), envir = globalenv())
    set.seed(SEMENTE)
    assign("IDX", unlist(lapply(split(seq_len(nrow(AN)), AN$pais), function(i) sample(i, min(length(i), 600)))), envir = globalenv())
  }
  assign("N_THREADS", 2L, envir = globalenv())
}
amostra_boot <- function(b) {
  set.seed(2025 + b)
  cl <- unique(AN[c("pais", "conglom")]); ids <- split(seq_len(nrow(AN)), AN$conglom)
  sel <- unlist(lapply(split(cl$conglom, droplevels(cl$pais)), function(u) sample(u, length(u), replace = TRUE)))
  AN[unlist(ids[sel], use.names = FALSE), ]
}
shap_de <- function(obj) {
  s <- predict(obj$fit, xgboost::xgb.DMatrix(aplicar_desenho(obj$des, AN[IDX, ])), predcontrib = TRUE)
  s <- s[, !colnames(s) %in% c("BIAS", "(Intercept)"), drop = FALSE]
  orig <- variavel_origem(colnames(s)); S <- abs(sapply(unique(orig), function(v) rowSums(s[, orig == v, drop = FALSE])))
  tibble(variavel = colnames(S), shap_w_dhs = colSums(S * AN$w_dhs[IDX]) / sum(AN$w_dhs[IDX]),
         shap_w_treino = colSums(S * AN$w_treino[IDX]) / sum(AN$w_treino[IDX]))
}
um_shap <- function(b, raiz, profundidade) {
  prepara(raiz); arq <- file.path(DIR_MOD, "cache", paste0("r08s_", b, ".rds")); if (file.exists(arq)) return(readRDS(arq))
  assign("GRADE_XGB", expand.grid(max_depth = profundidade, eta = 0.05, min_child_weight = 20, subsample = 0.8, colsample_bytree = 0.8), envir = globalenv())
  d <- if (b == 0) AN else amostra_boot(b); d$w_fold <- d$w_treino / mean(d$w_treino)
  obj <- ajustar_modelo("xgboost", d, PREDS, peso = "w_fold", semente = SEMENTE)
  res <- mutate(shap_de(obj), b = b, nrounds = obj$hiper[["nrounds"]], max_depth = profundidade); saveRDS(res, arq); res
}
motor_lgb <- function(wv) function(x, y, ...) {
  M <- do.call(cbind, lapply(names(x), function(v) { z <- x[[v]]
    if (is.factor(z)) { lv <- levels(z); m <- vapply(lv[-1], function(l) as.numeric(z == l), numeric(length(z))); m <- matrix(m, nrow = length(z)); colnames(m) <- paste0(v, "__", lv[-1]); m
    } else matrix(as.numeric(z), ncol = 1, dimnames = list(NULL, v)) }))
  bst <- lightgbm::lgb.train(params = list(objective = "binary", num_leaves = 31L, learning_rate = 0.1, num_threads = N_THREADS, verbosity = -1, seed = SEMENTE),
                             data = lightgbm::lgb.Dataset(M, label = as.integer(as.character(y)), weight = wv), nrounds = 150L, verbose = -1)
  imp <- lightgbm::lgb.importance(bst); g <- tapply(imp$Gain, sub("__.*$", "", imp$Feature), sum)
  out <- setNames(as.numeric(g[names(x)]), names(x)); out[is.na(out)] <- 0; out
}
um_boruta <- function(b, raiz) {
  prepara(raiz); arq <- file.path(DIR_MOD, "cache", paste0("r08b_", b, ".rds")); if (file.exists(arq)) return(readRDS(arq))
  d <- if (b == 0) AN else amostra_boot(b); preds <- intersect(PREDS, PRED_INDIVIDUAIS)
  X <- as.data.frame(d[preds]); for (v in preds) if (is.factor(X[[v]])) X[[v]] <- droplevels(X[[v]])
  set.seed(SEMENTE + b); t0 <- Sys.time()
  bo <- Boruta::Boruta(x = X, y = factor(d$nunca_rastreada, levels = c(0, 1)), getImp = motor_lgb(d$w_treino / mean(d$w_treino)), maxRuns = 200, doTrace = 0)
  res <- tibble(variavel = names(bo$finalDecision), decisao = as.character(bo$finalDecision), b = b, execucoes = nrow(bo$ImpHistory),
                imp_mediana = apply(bo$ImpHistory[, names(bo$finalDecision)], 2, function(z) median(z[is.finite(z)])), seg = as.numeric(difftime(Sys.time(), t0, units = "secs")))
  saveRDS(res, arq); res
}

source(file.path(RAIZ, "R", "00_config.R")); source(file.path(RAIZ, "R", "revisao", "r00_resumo.R"))
rot <- function(v) ifelse(v %in% names(ROTULOS), ROTULOS[v], v)
plan(multisession, workers = WORKERS)
if (PARTE == "shap") {
  an <- dados_de("principal")
  final <- ajustar_modelo("xgboost", an, preditores_para("primario"), peso = "w_treino")
  saveRDS(list(hiper = final$hiper), file.path(DIR_MOD, "r08_final_hiper.rds"))
  prof <- final$hiper[["max_depth"]]
  s <- bind_rows(future_map(0:B_SHAP, um_shap, raiz = RAIZ, profundidade = prof, .options = furrr_options(seed = TRUE, scheduling = Inf)))
  salvar(s, "T8_shap_bootstrap_todas.csv")
  res <- s |> group_by(b) |> mutate(posto = rank(-shap_w_dhs), posto_t = rank(-shap_w_treino)) |> ungroup()
  tab <- res |> filter(b > 0) |> group_by(variavel) |>
    summarise(shap_medio = mean(shap_w_dhs), shap_p2_5 = quantile(shap_w_dhs, .025), shap_p97_5 = quantile(shap_w_dhs, .975),
              posto_mediano = median(posto), posto_min = min(posto), posto_max = max(posto), freq_top5_pct = 100 * mean(posto <= 5),
              freq_top10_pct = 100 * mean(posto <= 10), freq_top5_pct_peso_treino = 100 * mean(posto_t <= 5), .groups = "drop") |>
    left_join(res |> filter(b == 0) |> select(variavel, shap_modelo_final = shap_w_dhs, posto_final = posto), by = "variavel") |>
    arrange(posto_final) |> mutate(rotulo = rot(variavel), .after = variavel)
  salvar(tab, "T8_shap_estabilidade.csv"); print(as.data.frame(tab), digits = 3)
} else {
  r <- bind_rows(future_map(0:B_BORUTA, um_boruta, raiz = RAIZ, .options = furrr_options(seed = TRUE, scheduling = Inf)))
  salvar(r, "T8_boruta_bootstrap_todas.csv")
  tab <- r |> filter(b > 0) |> group_by(variavel) |>
    summarise(freq_confirmada_pct = 100 * mean(decisao == "Confirmed"), freq_tentativa_pct = 100 * mean(decisao == "Tentative"),
              freq_rejeitada_pct = 100 * mean(decisao == "Rejected"), imp_mediana = median(imp_mediana), .groups = "drop") |>
    left_join(r |> filter(b == 0) |> select(variavel, decisao_amostra_original = decisao), by = "variavel") |>
    arrange(desc(freq_confirmada_pct), desc(imp_mediana)) |> mutate(rotulo = rot(variavel), .after = variavel)
  salvar(tab, "T8_boruta_estabilidade.csv"); print(as.data.frame(tab), digits = 3)
}
sessionInfo()
