# r03_diferencas.R | análise 3: diferenças de cada modelo contra o elastic net
# AUROC, Brier escalonado e benefício líquido (limiares 0,70, 0,80 e 0,90), agregados
# com o peso do esquema principal; AUROC média dentro do país; bootstrap pareado por
# conglomerado, estratificado por país, 2.000 réplicas, IC 95% percentil.
RAIZ <- here::here()
source(file.path(RAIZ, "R", "00_config.R")); source(file.path(RAIZ, "R", "revisao", "r00_resumo.R"))
source(file.path(RAIZ, "R", "revisao", "r00_boot.R"))
suppressMessages({ library(future); library(furrr) })
an <- dados_de("principal"); B <- 2000; M <- multiplicidades(an$conglom, an$pais, B, 2025)
LIM <- c(0.70, 0.80, 0.90)

cv <- bind_rows(le_pred("principal", "cv"), arrow::read_parquet(file.path(DIR_MOD, "r04_cv.parquet"))) |>
  mutate(cenario = "x") |> oof_de(an)
lo <- bind_rows(le_pred("principal", "loco"), arrow::read_parquet(file.path(DIR_MOD, "r04_loco.parquet"))) |>
  mutate(w = an$w_treino[linha], y = an$nunca_rastreada[linha])
larga <- function(d) { x <- tidyr::pivot_wider(select(d, linha, modelo, p), names_from = modelo, values_from = p) |> arrange(linha); stopifnot(nrow(x) == nrow(an), !anyNA(x)); x }

estat <- function(p, y, w, pr, prp, mult) {
  W <- sum(w * mult); ws <- w * mult
  prev <- sum(ws * y) / W
  nb <- vapply(LIM, function(t) { s <- p >= t; (sum(ws[s & y == 1]) - sum(ws[s & y == 0]) * t / (1 - t)) / W }, 0)
  c(auroc = auc_rapida(pr, ws), auroc_dentro_pais = mean(vapply(prp, function(z) auc_rapida(z$pr, ws[z$i]), 0)),
    brier_escalonado = 1 - (sum(ws * (y - p)^2) / W) / (prev * (1 - prev)), setNames(nb, paste0("beneficio_liquido_", LIM * 100)))
}
y <- an$nunca_rastreada; w <- an$w_treino
id <- match(an$conglom, rownames(M)); ipais <- split(seq_len(nrow(an)), droplevels(an$pais))
plan(multisession, workers = 4)
calc <- function(d, validacao) {
  X <- larga(d); modelos <- setdiff(names(X), "linha")
  res <- future_map(modelos, function(m) {
    p <- X[[m]]; pr <- prep_auc(y, p); prp <- lapply(ipais, function(i) list(i = i, pr = prep_auc(y[i], p[i])))
    list(est = estat(p, y, w, pr, prp, rep(1, length(y))), boot = sapply(seq_len(B), function(b) estat(p, y, w, pr, prp, M[id, b])))
  }, .options = furrr_options(seed = TRUE)) |> setNames(modelos)
  ref <- res$glmnet
  bind_rows(lapply(setdiff(modelos, "glmnet"), function(m) {
    dif <- res[[m]]$boot - ref$boot
    tibble(validacao = validacao, modelo = m, medida = names(ref$est), valor_modelo = res[[m]]$est, valor_elastic_net = ref$est,
           diferenca = res[[m]]$est - ref$est, ic_inf = apply(dif, 1, quantile, 0.025), ic_sup = apply(dif, 1, quantile, 0.975))
  }))
}
tab <- bind_rows(calc(cv, "Validação cruzada"), calc(lo, "Entre países"))
salvar(tab, "T3_diferencas_vs_elastic_net.csv")
print(as.data.frame(filter(tab, medida %in% c("auroc", "brier_escalonado"))), digits = 3)
sessionInfo()
