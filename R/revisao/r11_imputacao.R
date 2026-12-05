# r11_imputacao.R | análise 10: imputação múltipla (mice, m = 20) dentro de cada partição
# A categoria "ausente" passa a NA nos preditores com dados ausentes verdadeiros. O modelo
# de imputação é estimado só nas linhas de treino (argumento ignore). Nas linhas de teste
# o desfecho é apagado antes de imputar (é desconhecido na aplicação) e imputado a partir
# do modelo de treino. Na validação cruzada o país entra no modelo; na validação entre
# países não entra (o país de teste não existe no treino).
RAIZ <- here::here()
suppressMessages({ library(future); library(furrr) })
M_IMP <- 20; WORKERS <- as.integer(Sys.getenv("R_WORKERS", "3"))
um <- function(t, raiz, m) {
  setwd(raiz)
  suppressMessages(source(file.path(raiz, "R", "00_config.R"))); source(file.path(raiz, "R", "revisao", "r00_resumo.R"))
  assign("N_THREADS", 2L, envir = globalenv())
  arq <- file.path(DIR_MOD, "cache", paste0(t$id, ".rds")); if (file.exists(arq)) return(arq)
  an <- dados_de("principal"); preds <- preditores_para("primario")
  fat <- preds[vapply(an[preds], is.factor, logical(1))]
  alvo <- fat[vapply(fat, function(v) any(an[[v]] == "ausente"), logical(1))]
  for (v in alvo) { x <- an[[v]]; x[x == "ausente"] <- NA; an[[v]] <- droplevels(x) }
  for (v in setdiff(fat, alvo)) an[[v]] <- droplevels(an[[v]])
  if (t$tipo == "cv") { fold <- folds_grupo(an$conglom, CV_PARTICOES, semente = SEMENTE + 1); i_te <- which(fold == t$k); i_tr <- which(fold != t$k)
  } else { i_te <- which(an$pais == t$pais); i_tr <- which(an$pais != t$pais) }
  d <- as.data.frame(an[c(i_tr, i_te), c(preds, "nunca_rastreada", "pais")])
  d$pais <- factor(d$pais)
  d$nunca_rastreada <- factor(d$nunca_rastreada, levels = c(0, 1)); ign <- rep(c(FALSE, TRUE), c(length(i_tr), length(i_te)))
  d$nunca_rastreada[ign] <- NA
  if (t$tipo == "loco") d$pais <- NULL
  ini <- mice::make.method(d); met <- ini; met[] <- ""
  for (v in c(alvo, "nunca_rastreada")) met[v] <- if (nlevels(d[[v]]) == 2) "logreg" else "polyreg"
  set.seed(2025 + t$semente); t0 <- Sys.time()
  imp <- mice::mice(d, m = m, maxit = 5, method = met, ignore = ign, printFlag = FALSE)
  base_hip <- function(mod) { h <- readRDS(file.path(DIR_MOD, "cache", if (t$tipo == "cv") paste0("cv_principal_", mod, "_1_", t$k, ".rds") else paste0("loco_principal_", mod, "_", t$pais, ".rds")))$hiper; setNames(h$valor, h$parametro) }
  G0x <- GRADE_XGB; hg <- base_hip("glmnet"); hx <- base_hip("xgboost")
  assign("GRADE_GLMNET", unname(hg["alpha"]), envir = globalenv())
  assign("GRADE_XGB", G0x[G0x$max_depth == hx["max_depth"], ][1, ], envir = globalenv())
  res <- lapply(seq_len(m), function(i) {
    cp <- mice::complete(imp, i)[preds]
    tr <- an[i_tr, ]; te <- an[i_te, ]
    for (v in alvo) { tr[[v]] <- cp[[v]][seq_along(i_tr)]; te[[v]] <- cp[[v]][length(i_tr) + seq_along(i_te)] }
    tr$w_fold <- tr$w_treino / mean(tr$w_treino)
    bind_rows(lapply(c("glmnet", "xgboost"), function(mod) {
      obj <- ajustar_modelo(mod, tr, preds, peso = "w_fold", semente = if (t$tipo == "cv") SEMENTE + 100 + t$k else SEMENTE)
      tibble(imputacao = i, modelo = mod, linha = i_te, p = as.numeric(prever(obj, te)))
    }))
  })
  saveRDS(list(t = t, pred = bind_rows(res), alvo = alvo, metodos = met[met != ""], eventos = imp$loggedEvents, seg = as.numeric(difftime(Sys.time(), t0, units = "secs"))), arq)
  arq
}
source(file.path(RAIZ, "R", "00_config.R")); source(file.path(RAIZ, "R", "revisao", "r00_resumo.R")); source(file.path(RAIZ, "R", "revisao", "r00_boot.R"))
an <- dados_de("principal"); pa <- levels(droplevels(an$pais))
tarefas <- c(lapply(1:5, function(k) list(tipo = "cv", k = k, semente = k, id = paste0("r11_cv_", k))),
             lapply(pa, function(j) list(tipo = "loco", pais = j, semente = 100 + match(j, pa), id = paste0("r11_loco_", j))))
plan(multisession, workers = WORKERS)
invisible(future_map(tarefas, um, raiz = RAIZ, m = M_IMP, .options = furrr_options(seed = TRUE, scheduling = Inf)))

x <- lapply(tarefas, function(t) readRDS(file.path(DIR_MOD, "cache", paste0(t$id, ".rds"))))
d <- bind_rows(lapply(x, function(z) mutate(z$pred, validacao = z$t$tipo)))
salvar(tibble(variavel = names(x[[1]]$metodos), metodo = x[[1]]$metodos), "T10_modelo_de_imputacao.csv")
B <- 200; MM <- multiplicidades(an$conglom, an$pais, B, 2025); id <- match(an$conglom, rownames(MM)); ip <- split(seq_len(nrow(an)), droplevels(an$pais))
trans <- list(auroc = list(f = qlogis, i = plogis), auroc_dentro_pais = list(f = qlogis, i = plogis), inclinacao = list(f = identity, i = identity), oe = list(f = log, i = exp), brier_escalonado = list(f = identity, i = identity))
estat <- function(p, y, w, pr, prp, mult) {
  ww <- w * unname(mult); prev <- sum(ww * y) / sum(ww); lp <- logit(p)
  c(auroc = auc_rapida(pr, ww), auroc_dentro_pais = mean(vapply(prp, function(z) auc_rapida(z$pr, ww[z$i]), 0)),
    inclinacao = unname(suppressWarnings(glm.fit(cbind(1, lp), y, weights = ww / mean(ww), family = quasibinomial())$coefficients[2])),
    oe = sum(ww * y) / sum(ww * p), brier_escalonado = 1 - (sum(ww * (y - p)^2) / sum(ww)) / (prev * (1 - prev)))
}
avalia <- function(p) {
  y <- an$nunca_rastreada; w <- an$w_treino; pr <- prep_auc(y, p); prp <- lapply(ip, function(i) list(i = i, pr = prep_auc(y[i], p[i])))
  list(est = estat(p, y, w, pr, prp, rep(1, length(y))), boot = sapply(seq_len(B), function(b) estat(p, y, w, pr, prp, MM[id, b])))
}
rubin <- function(q, u) { m <- length(q); t <- mean(u) + (1 + 1 / m) * var(q); gl <- (m - 1) * (1 + mean(u) / ((1 + 1 / m) * var(q)))^2
  c(q = mean(q), se = sqrt(t), gl = gl, fmi = (1 + 1 / m) * var(q) / t) }
plan(multisession, workers = WORKERS)
tab <- list(); porpais <- list()
for (v in c("cv", "loco")) for (mod in c("glmnet", "xgboost")) {
  av <- future_map(seq_len(M_IMP), function(i) { z <- d[d$validacao == v & d$modelo == mod & d$imputacao == i, ]; z <- z[order(z$linha), ]; stopifnot(nrow(z) == nrow(an)); avalia(z$p) }, .options = furrr_options(seed = TRUE))
  ref <- le_pred("principal", v, mod)
  if (v == "cv") ref <- filter(ref, repeticao == 1)
  ref <- arrange(ref, linha); rf <- avalia(ref$p)
  for (k in names(trans)) {
    tr <- trans[[k]]; q <- vapply(av, function(a) tr$f(a$est[[k]]), 0); u <- vapply(av, function(a) var(tr$f(a$boot[k, ])), 0); r <- rubin(q, u)
    h <- qt(.975, r[["gl"]]) * r[["se"]]
    tab[[length(tab) + 1]] <- tibble(validacao = v, modelo = mod, medida = k, imputacao_multipla = tr$i(r[["q"]]), mi_ic_inf = tr$i(r[["q"]] - h), mi_ic_sup = tr$i(r[["q"]] + h), fracao_informacao_ausente = r[["fmi"]],
      principal_categoria_ausente = rf$est[[k]], principal_ic_inf = unname(quantile(rf$boot[k, ], .025)), principal_ic_sup = unname(quantile(rf$boot[k, ], .975)), diferenca = tr$i(r[["q"]]) - rf$est[[k]])
  }
  if (v == "loco") {
    pp <- lapply(seq_len(M_IMP), function(i) { z <- d[d$validacao == v & d$modelo == mod & d$imputacao == i, ]; z <- z[order(z$linha), ]
      medidas_loco(loco_de(mutate(z, cenario = "mi", modelo = mod, pais_fora = as.character(an$pais[linha])), an), com_ici = FALSE) })
    pp <- bind_rows(pp, .id = "imputacao")
    comb <- pp |> group_by(cenario, modelo, pais_fora) |> group_modify(function(z, ...) {
      a <- rubin(logit(z$auroc), z$se_logit_auc^2); s <- rubin(z$inclinacao, z$se_inclinacao^2); o <- rubin(log(z$oe), z$se_log_oe^2); it <- rubin(z$intercepto, z$se_intercepto^2); br <- rubin(z$brier, z$se_brier^2)
      tibble(auroc = plogis(a[["q"]]), se_logit_auc = a[["se"]], inclinacao = s[["q"]], se_inclinacao = s[["se"]], oe = exp(o[["q"]]), se_log_oe = o[["se"]], intercepto = it[["q"]], se_intercepto = it[["se"]], brier = br[["q"]], se_brier = br[["se"]], ressalva_auroc = FALSE) }) |> ungroup()
    porpais[[mod]] <- comb
  }
}
salvar(bind_rows(tab), "T10_imputacao_multipla_vs_principal.csv")
salvar(bind_rows(porpais), "T10_imputacao_loco_por_pais.csv"); salvar(meta_loco(bind_rows(porpais)), "T10_imputacao_loco_metanalise.csv")
print(as.data.frame(bind_rows(tab)), digits = 3)
print(as.data.frame(filter(meta_loco(bind_rows(porpais)), medida %in% c("auroc", "inclinacao", "oe"))), digits = 3)
sessionInfo()
