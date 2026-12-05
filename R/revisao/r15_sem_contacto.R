# r15_sem_contacto.R | robustez: modelos sem o teste de HIV prévio e sem os seis preditores
# de contacto com os serviços de saúde (elastic net e XGBoost; validação cruzada 5 x 3 e
# entre países). Diferenças face ao modelo principal com bootstrap pareado por
# conglomerado (2.000 réplicas, estratificado por país) e utilidade na curva de decisão.
RAIZ <- here::here()
source(file.path(RAIZ, "R", "revisao", "r00_tarefas.R"))
suppressMessages({ library(future); library(furrr) })
carregar_ambiente(RAIZ, 8L)
source(file.path(RAIZ, "R", "revisao", "r00_resumo.R")); source(file.path(RAIZ, "R", "revisao", "r00_boot.R"))
source(file.path(RAIZ, "R", "revisao", "r00_tarefas.R"))  # repõe as definições de cenário
paises <- levels(droplevels(AN$pais)); CEN <- c("sem_hiv", "sem_contacto"); MOD <- c("glmnet", "xgboost")
for (cen in CEN) cat(cen, "| preditores:", length(preds_cenario(cen)), "| retirados:", paste(setdiff(PREDS, preds_cenario(cen)), collapse = ", "), "\n")
lista <- unlist(lapply(CEN, function(cen) c(tarefas_loco(cen, MOD, paises), tarefas_cv(cen, MOD))), recursive = FALSE)
rodar_um <- function(t, raiz, th) {
  tryCatch({ source(file.path(raiz, "R", "revisao", "r00_tarefas.R")); executar(t, raiz, th) },
           error = function(e) paste("ERRO", t$id, conditionMessage(e)))
}
falta <- Filter(function(t) !file.exists(file.path(DIR_MOD, "cache", paste0(t$id, ".rds"))), lista)
message(length(lista), " ajustes; ", length(falta), " por fazer")
t0 <- Sys.time(); res <- list()
for (f in list(list(m = "glmnet", th = 1L), list(m = "xgboost", th = 2L))) {
  x <- falta[vapply(falta, function(t) t$modelo == f$m, TRUE)]; if (!length(x)) next
  plan(multisession, workers = 4)
  res <- c(res, future_map(x, rodar_um, raiz = RAIZ, th = f$th, .options = furrr_options(seed = TRUE, scheduling = Inf)))
  plan(sequential)
  message(f$m, " concluído aos ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min")
}
erros <- grep("^ERRO", unlist(res), value = TRUE); if (length(erros)) print(erros)
message("erros: ", length(erros)); stopifnot(!length(erros))

# ---- resumos ----------------------------------------------------------------
an <- dados_de("principal")
todos <- c("principal", CEN)
cv <- bind_rows(lapply(todos, function(cen) bind_rows(lapply(MOD, function(m) le_pred(cen, "cv", m))))) |> oof_de(an)
lo <- bind_rows(lapply(todos, function(cen) bind_rows(lapply(MOD, function(m) le_pred(cen, "loco", m))))) |> loco_de(an)
stopifnot(nrow(cv) == 6 * nrow(an), nrow(lo) == 6 * nrow(an))
salvar(linha_cv(cv), "T13_sem_contacto_cv.csv")
l <- linha_loco(lo)
salvar(l$linha, "T13_sem_contacto_loco.csv"); salvar(l$por_pais, "T13_sem_contacto_loco_por_pais.csv"); salvar(l$meta, "T13_sem_contacto_loco_metanalise.csv")

util <- lo |> group_by(cenario, modelo) |> group_modify(function(d, ...) {
  dca <- beneficio_liquido(d$y, d$p, d$w_pool); g <- dca$nb_modelo - pmax(dca$nb_todas, dca$nb_nenhuma)
  cap <- captura_topo(d$y, d$p, d$w_pool)
  tibble(limiar_ganho_min = min(dca$limiar[g > 0.001]), limiar_ganho_max = max(dca$limiar[g > 0.001]), ganho_maximo = max(g),
         limiar_ganho_maximo = dca$limiar[which.max(g)], captura_10 = cap$captura[1], captura_20 = cap$captura[2], captura_30 = cap$captura[3], ppv_10 = cap$ppv[1])
}) |> ungroup()
salvar(util, "T13_sem_contacto_decisao.csv")

B <- 2000; M <- multiplicidades(an$conglom, an$pais, B, 2025); LIM <- c(0.70, 0.80, 0.90)
y <- an$nunca_rastreada; w <- an$w_treino; id <- match(an$conglom, rownames(M)); ipais <- split(seq_len(nrow(an)), droplevels(an$pais))
estat <- function(p, pr, prp, mult) {
  ws <- w * mult; W <- sum(ws); prev <- sum(ws * y) / W
  nb <- vapply(LIM, function(t) { s <- p >= t; (sum(ws[s & y == 1]) - sum(ws[s & y == 0]) * t / (1 - t)) / W }, 0)
  c(auroc = auc_rapida(pr, ws), auroc_dentro_pais = mean(vapply(prp, function(z) auc_rapida(z$pr, ws[z$i]), 0)),
    brier_escalonado = 1 - (sum(ws * (y - p)^2) / W) / (prev * (1 - prev)), setNames(nb, paste0("beneficio_liquido_", LIM * 100)))
}
grelha <- expand.grid(cenario = todos, modelo = MOD, validacao = c("Validação cruzada", "Entre países"), stringsAsFactors = FALSE)
plan(multisession, workers = 4)
av <- future_map(seq_len(nrow(grelha)), function(i) {
  g <- grelha[i, ]; d <- if (g$validacao == "Entre países") lo else cv
  d <- d[d$cenario == g$cenario & d$modelo == g$modelo, ]; d <- d[order(d$linha), ]; stopifnot(identical(as.integer(d$linha), seq_along(y)))
  p <- d$p; pr <- prep_auc(y, p); prp <- lapply(ipais, function(j) list(i = j, pr = prep_auc(y[j], p[j])))
  list(est = estat(p, pr, prp, rep(1, length(y))), boot = sapply(seq_len(B), function(b) estat(p, pr, prp, M[id, b])))
}, .options = furrr_options(seed = TRUE))
dif <- bind_rows(lapply(which(grelha$cenario != "principal"), function(i) {
  g <- grelha[i, ]; r <- which(grelha$cenario == "principal" & grelha$modelo == g$modelo & grelha$validacao == g$validacao)
  d <- av[[i]]$boot - av[[r]]$boot
  tibble(validacao = g$validacao, cenario = g$cenario, modelo = g$modelo, medida = names(av[[i]]$est), valor = av[[i]]$est, valor_principal = av[[r]]$est,
         diferenca = av[[i]]$est - av[[r]]$est, ic_inf = apply(d, 1, quantile, 0.025), ic_sup = apply(d, 1, quantile, 0.975))
}))
salvar(dif, "T13_sem_contacto_diferencas.csv")
options(width = 200)
print(as.data.frame(linha_cv(cv)), digits = 3)
print(as.data.frame(select(l$linha, cenario, modelo, auroc_agrupada, auroc_dentro_pais, inclinacao_agrupada, oe_agrupada, meta_auroc_estimativa, meta_auroc_ic_inf, meta_auroc_ic_sup, meta_inclinacao_estimativa, meta_oe_estimativa)), digits = 3)
print(as.data.frame(util), digits = 3)
print(as.data.frame(dif), digits = 3)
message("tempo total: ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min")
sessionInfo()
