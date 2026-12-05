# r13_shap_calibrado.R | SHAP do XGBoost com o peso calibrado (w_treino), em todas as mulheres
# (a) modelo final (r12); (b) 15 partições da validação cruzada; (c) 200 bootstraps de
# conglomerados (mesmas amostras de r08). O peso original das DHS (w_dhs) fica como
# sensibilidade. Substitui o SHAP calculado em até 600 mulheres por país com w_dhs.
RAIZ <- here::here()
suppressMessages({ library(future); library(furrr) })
WORKERS <- as.integer(Sys.getenv("R_WORKERS", "3")); B_SHAP <- 200

prepara <- function(raiz) {
  setwd(raiz)
  if (!exists("AN", envir = globalenv())) {
    suppressMessages(source(file.path(raiz, "R", "00_config.R"))); source(file.path(raiz, "R", "revisao", "r00_resumo.R"), local = FALSE)
    assign("AN", dados_de("principal"), envir = globalenv()); assign("PREDS", preditores_para("primario"), envir = globalenv())
  }
  assign("N_THREADS", 2L, envir = globalenv())
}
shap_de <- function(obj, i = seq_len(nrow(AN))) {
  s <- predict(obj$fit, xgboost::xgb.DMatrix(aplicar_desenho(obj$des, AN[i, ])), predcontrib = TRUE)
  s <- s[, !colnames(s) %in% c("BIAS", "(Intercept)"), drop = FALSE]
  orig <- variavel_origem(colnames(s)); S <- sapply(unique(orig), function(v) abs(rowSums(s[, orig == v, drop = FALSE])))
  tibble(variavel = colnames(S), shap_w_treino = colSums(S * AN$w_treino[i]) / sum(AN$w_treino[i]),
         shap_w_dhs = colSums(S * AN$w_dhs[i]) / sum(AN$w_dhs[i]))
}
um_particao <- function(t, raiz) {
  prepara(raiz); arq <- file.path(DIR_MOD, "cache", paste0("r13f_", t$r, "_", t$k, ".rds")); if (file.exists(arq)) return(readRDS(arq))
  fold <- folds_grupo(AN$conglom, CV_PARTICOES, semente = SEMENTE + t$r)
  tr <- AN[fold != t$k, ]; tr$w_treino_fold <- tr$w_treino / mean(tr$w_treino)
  obj <- ajustar_modelo("xgboost", tr, PREDS, peso = "w_treino_fold", semente = SEMENTE + 100 * t$r + t$k)
  i <- which(fold == t$k)
  guardado <- readRDS(file.path(DIR_MOD, "cache", paste0("cv_principal_xgboost_", t$r, "_", t$k, ".rds")))$pred
  stopifnot(identical(sort(as.integer(guardado$linha)), i))
  dif <- max(abs(prever(obj, AN[guardado$linha, ]) - guardado$p))
  res <- mutate(shap_de(obj, i), repeticao = t$r, particao = t$k, nrounds = obj$hiper[["nrounds"]], dif_max_previsoes = dif)
  saveRDS(res, arq); res
}
um_boot <- function(b, raiz, profundidade) {
  prepara(raiz); arq <- file.path(DIR_MOD, "cache", paste0("r13b_", b, ".rds")); if (file.exists(arq)) return(readRDS(arq))
  assign("GRADE_XGB", expand.grid(max_depth = profundidade, eta = 0.05, min_child_weight = 20, subsample = 0.8, colsample_bytree = 0.8), envir = globalenv())
  set.seed(2025 + b)
  cl <- unique(AN[c("pais", "conglom")]); ids <- split(seq_len(nrow(AN)), AN$conglom)
  sel <- unlist(lapply(split(cl$conglom, droplevels(cl$pais)), function(u) sample(u, length(u), replace = TRUE)))
  d <- AN[unlist(ids[sel], use.names = FALSE), ]; d$w_fold <- d$w_treino / mean(d$w_treino)
  obj <- ajustar_modelo("xgboost", d, PREDS, peso = "w_fold", semente = SEMENTE)
  res <- mutate(shap_de(obj), b = b, nrounds = obj$hiper[["nrounds"]]); saveRDS(res, arq); res
}

t0 <- Sys.time()
prepara(RAIZ)
rot <- function(v) ifelse(v %in% names(ROTULOS), ROTULOS[v], v)
final <- readRDS(file.path(DIR_MOD, "r12_modelos_finais.rds"))$xgboost
fin <- shap_de(final) |> mutate(posto = rank(-shap_w_treino), posto_dhs = rank(-shap_w_dhs)) |> arrange(posto) |>
  mutate(rotulo = rot(variavel), .after = variavel)
salvar(fin, "T12_shap_final.csv"); print(as.data.frame(fin), digits = 3)
prof <- final$hiper[["max_depth"]]

plan(multisession, workers = WORKERS)
op <- furrr_options(seed = TRUE, scheduling = Inf)
tarefas <- unlist(lapply(1:3, function(r) lapply(1:5, function(k) list(r = r, k = k))), recursive = FALSE)
f <- bind_rows(future_map(tarefas, um_particao, raiz = RAIZ, .options = op))
salvar(f, "T12_shap_particoes.csv")
cat("maior diferença das previsões face à validação cruzada guardada:", max(f$dif_max_previsoes), "\n")
ep <- f |> group_by(repeticao, particao) |> mutate(posto = rank(-shap_w_treino)) |> group_by(variavel) |>
  summarise(posto_mediano = median(posto), posto_min = min(posto), posto_max = max(posto), pct_top10 = 100 * mean(posto <= 10), .groups = "drop") |>
  arrange(posto_mediano)
salvar(ep, "T12_shap_estabilidade_particoes.csv"); print(as.data.frame(ep), digits = 3)
cat("partições concluídas aos", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")

s <- bind_rows(future_map(seq_len(B_SHAP), um_boot, raiz = RAIZ, profundidade = prof, .options = op))
salvar(s, "T12_shap_bootstrap_todas.csv")
tab <- s |> group_by(b) |> mutate(posto = rank(-shap_w_treino), posto_d = rank(-shap_w_dhs)) |> group_by(variavel) |>
  summarise(shap_medio = mean(shap_w_treino), shap_p2_5 = quantile(shap_w_treino, .025), shap_p97_5 = quantile(shap_w_treino, .975),
            posto_mediano = median(posto), posto_min = min(posto), posto_max = max(posto), freq_top5_pct = 100 * mean(posto <= 5),
            freq_top10_pct = 100 * mean(posto <= 10), freq_top5_pct_peso_dhs = 100 * mean(posto_d <= 5), .groups = "drop") |>
  left_join(select(fin, variavel, shap_modelo_final = shap_w_treino, posto_final = posto), by = "variavel") |>
  arrange(posto_final) |> mutate(rotulo = rot(variavel), .after = variavel)
salvar(tab, "T12_shap_estabilidade.csv"); print(as.data.frame(tab), digits = 3)
cat("tempo total:", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
sessionInfo()
