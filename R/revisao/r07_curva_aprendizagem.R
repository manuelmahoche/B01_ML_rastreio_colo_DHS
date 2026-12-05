# r07_curva_aprendizagem.R | análise 7: curva de aprendizagem (elastic net e XGBoost)
# A) validação cruzada (5 partições da repetição 1): treino com 10, 25, 50, 75 e 100%
#    dos conglomerados de treino (sorteio estratificado por país), 20 repetições.
# B) entre países: treino com 3, 6, 9 ou 12 países sorteados, 20 combinações.
# Hiperparâmetros: alpha (elastic net) e profundidade (XGBoost) fixos nos escolhidos no
# ajuste principal da mesma partição/país; lambda e nº de árvores reestimados em cada ajuste.
RAIZ <- here::here()
suppressMessages({ library(future); library(furrr) })
WORKERS <- as.integer(Sys.getenv("R_WORKERS", "3"))
um <- function(t, raiz) {
  setwd(raiz)
  if (!exists("AN", envir = globalenv())) {
    suppressMessages(source(file.path(raiz, "R", "00_config.R"))); source(file.path(raiz, "R", "revisao", "r00_resumo.R"), local = FALSE)
    assign("AN", dados_de("principal"), envir = globalenv()); assign("PREDS", preditores_para("primario"), envir = globalenv())
    assign("G0", list(GRADE_XGB, GRADE_GLMNET), envir = globalenv())
  }
  arq <- file.path(DIR_MOD, "cache", paste0(t$id, ".rds")); if (file.exists(arq)) return(arq)
  assign("N_THREADS", 2L, envir = globalenv())
  base <- readRDS(file.path(DIR_MOD, "cache", t$ref))$hiper
  h <- setNames(base$valor, base$parametro)
  if (t$modelo == "glmnet") assign("GRADE_GLMNET", unname(h["alpha"]), envir = globalenv())
  if (t$modelo == "xgboost") assign("GRADE_XGB", G0[[1]][G0[[1]]$max_depth == h["max_depth"], ][1, ], envir = globalenv())
  set.seed(2025 + t$semente)
  if (t$tipo == "fracao") {
    fold <- folds_grupo(AN$conglom, CV_PARTICOES, semente = SEMENTE + 1); i_te <- which(fold == t$k)
    tr <- AN[fold != t$k, ]; te <- AN[i_te, ]
    set.seed(2025 + t$semente)
    cl <- unique(tr[c("pais", "conglom")])
    sel <- unlist(lapply(split(cl$conglom, droplevels(cl$pais)), function(u) sample(u, max(2, round(t$nivel * length(u))))))
    tr <- tr[tr$conglom %in% sel, ]
  } else {
    outros <- setdiff(levels(droplevels(AN$pais)), t$pais)
    i_te <- which(AN$pais == t$pais); te <- AN[i_te, ]; tr <- AN[AN$pais %in% sample(outros, t$nivel), ]
  }
  tr$w_fold <- tr$w_treino / mean(tr$w_treino)
  obj <- ajustar_modelo(t$modelo, tr, PREDS, peso = "w_fold", semente = SEMENTE)
  saveRDS(list(t = t, linha = i_te, p = as.numeric(prever(obj, te)), n_treino = nrow(tr), paises_treino = length(unique(tr$pais))), arq)
  arq
}
tarefas <- list(); i <- 0
for (m in c("glmnet", "xgboost")) {
  for (f in c(1, 0.10, 0.25, 0.50, 0.75)) for (r in seq_len(if (f == 1) 1 else 20)) for (k in 1:5) {
    i <- i + 1; tarefas[[i]] <- list(tipo = "fracao", modelo = m, nivel = f, rep = r, k = k, semente = 1000 * r + k + round(100 * f) * 100000,
      ref = paste0("cv_principal_", m, "_1_", k, ".rds"), id = paste("r07f", m, 100 * f, r, k, sep = "_"))
  }
  pa <- c("BF", "CD", "CI", "GH", "KE", "LS", "ML", "MW", "MZ", "NG", "SN", "TZ", "ZM")
  for (n in c(12, 3, 6, 9)) for (r in seq_len(if (n == 12) 1 else 20)) for (j in pa) {
    i <- i + 1; tarefas[[i]] <- list(tipo = "paises", modelo = m, nivel = n, rep = r, pais = j, semente = 1000 * r + match(j, pa) + n * 100000,
      ref = paste0("loco_principal_", m, "_", j, ".rds"), id = paste("r07p", m, n, r, j, sep = "_"))
  }
}
message(length(tarefas), " ajustes")
plan(multisession, workers = WORKERS)
invisible(future_map(tarefas, um, raiz = RAIZ, .options = furrr_options(seed = TRUE, scheduling = Inf)))

source(file.path(RAIZ, "R", "00_config.R")); source(file.path(RAIZ, "R", "revisao", "r00_resumo.R"))
an <- dados_de("principal")
x <- lapply(tarefas, function(t) readRDS(file.path(DIR_MOD, "cache", paste0(t$id, ".rds"))))
d <- bind_rows(lapply(x, function(z) tibble(tipo = z$t$tipo, modelo = z$t$modelo, nivel = z$t$nivel, rep = z$t$rep, linha = z$linha, p = z$p, n_treino = z$n_treino)))
porrep <- d |> mutate(y = an$nunca_rastreada[linha], w = an$w_treino[linha], pais = an$pais[linha]) |>
  group_by(tipo, modelo, nivel, rep) |>
  group_modify(function(z, ...) tibble(auroc_agrupada = auc_w(z$y, z$p, z$w), auroc_dentro_pais = dentro_pais(z, "w"), n_treino_medio = mean(z$n_treino))) |> ungroup()
salvar(porrep, "T7_curva_aprendizagem_por_repeticao.csv")
res <- porrep |> tidyr::pivot_longer(starts_with("auroc"), names_to = "medida", values_to = "auroc") |>
  group_by(tipo, modelo, nivel, medida) |>
  summarise(repeticoes = n(), media = mean(auroc), ic_inf = quantile(auroc, .025), ic_sup = quantile(auroc, .975), n_treino_medio = mean(n_treino_medio), .groups = "drop")
salvar(res, "T7_curva_aprendizagem.csv")
g <- res |> mutate(x = ifelse(tipo == "fracao", 100 * nivel, nivel),
                   painel = ifelse(tipo == "fracao", "Cross-validation: % of training clusters", "Cross-country: number of training countries"),
                   Model = c(glmnet = "Elastic net", xgboost = "XGBoost")[modelo],
                   medida = c(auroc_agrupada = "Pooled AUROC", auroc_dentro_pais = "Mean within-country AUROC")[medida]) |>
  ggplot(aes(x, media, colour = Model)) + geom_line() + geom_pointrange(aes(ymin = ic_inf, ymax = ic_sup), size = 0.3) +
  facet_grid(medida ~ painel, scales = "free") + labs(x = NULL, y = "AUROC (mean and 95% percentile interval)", colour = NULL) +
  theme_minimal(base_size = 10) + theme(legend.position = "bottom")
ggsave(file.path(DIR_OUT, "revisao", "F7_curva_aprendizagem.png"), g, width = 8, height = 5.5, dpi = 300, bg = "white")
print(as.data.frame(res), digits = 3)
sessionInfo()
