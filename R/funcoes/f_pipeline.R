# =============================================================================
# f_pipeline.R | validação cruzada agrupada e validação interna-externa (LOCO)
# =============================================================================

# Base analítica para um desfecho
base_analitica <- function(base, desfecho = c("primario", "secundario"), idade_min = IDADE_MIN_PRINCIPAL) {
  desfecho <- match.arg(desfecho)
  an <- filter(base, idade >= idade_min, rastreio_resposta == "valida")
  if (desfecho == "secundario") an <- filter(an, visitou_us_12m %in% 1)
  an |> mutate(w_treino = w_treino / mean(w_treino))
}

preditores_para <- function(desfecho, preds = PRED_PRINCIPAIS) {
  # no desfecho secundário a visita à unidade define a população: sai do modelo
  if (desfecho == "secundario") setdiff(preds, "visitou_us") else preds
}

# Importância SHAP (média do |SHAP| por variável original) para xgboost
shap_importancia_xgb <- function(obj, dados, w = rep(1, nrow(dados)), n_max = 5000, semente = SEMENTE) {
  set.seed(semente)
  idx <- if (nrow(dados) > n_max) sample.int(nrow(dados), n_max) else seq_len(nrow(dados))
  X <- aplicar_desenho(obj$des, dados[idx, ])
  s <- predict(obj$fit, xgboost::xgb.DMatrix(X), predcontrib = TRUE)
  s <- s[, !colnames(s) %in% c("BIAS", "(Intercept)"), drop = FALSE]  # 1.x / 3.x
  orig <- variavel_origem(colnames(s))
  agg <- sapply(unique(orig), function(v) rowSums(s[, orig == v, drop = FALSE]))
  tibble(variavel = colnames(agg),
         media_abs_shap = colSums(abs(agg) * w[idx]) / sum(w[idx]))
}

# ---- Validação cruzada agrupada por conglomerado -----------------------------
rodar_cv <- function(an, preds, modelos = MODELOS, peso = "w_treino",
                     particoes = CV_PARTICOES, repeticoes = CV_REPETICOES, rotulo = "principal") {
  preds_parc <- intersect(preds, PRED_INDIVIDUAIS)
  res <- list(); imp <- list(); hip <- list()
  for (r in seq_len(repeticoes)) {
    fold <- folds_grupo(an$conglom, particoes, semente = SEMENTE + r)
    for (k in seq_len(particoes)) {
      tr <- an[fold != k, ]; te <- an[fold == k, ]
      tr$w_treino_fold <- tr[[peso]] / mean(tr[[peso]])
      for (m in modelos) {
        t0 <- Sys.time()
        obj <- ajustar_modelo(m, tr, if (m == "parcimonioso") preds_parc else preds,
                              peso = "w_treino_fold", semente = SEMENTE + 100 * r + k,
                              boot_parc = min(PARC_BOOT, 100))
        p <- prever(obj, te)
        res[[length(res) + 1]] <- tibble(cenario = rotulo, modelo = m, repeticao = r, particao = k,
                                         linha = which(fold == k), p = p)
        hip[[length(hip) + 1]] <- tibble(cenario = rotulo, modelo = m, repeticao = r, particao = k,
                                         parametro = names(obj$hiper), valor = as.numeric(obj$hiper))
        if (m == "xgboost") {
          imp[[length(imp) + 1]] <- shap_importancia_xgb(obj, te, te$w_dhs) |>
            mutate(repeticao = r, particao = k)
        }
        message(sprintf("[%s] rep %d, partição %d, %-12s %5.1f s", rotulo, r, k, m,
                        as.numeric(difftime(Sys.time(), t0, units = "secs"))))
      }
    }
  }
  list(pred = bind_rows(res), hiper = bind_rows(hip), shap_folds = bind_rows(imp))
}

# Resume as previsões fora da partição: média entre repetições por mulher
resumir_cv <- function(an, cv, peso_avaliacao = "w_treino", B = BOOT_IC) {
  oof <- cv$pred |>
    group_by(cenario, modelo, linha) |>
    summarise(p = mean(p), .groups = "drop") |>
    mutate(y = an$nunca_rastreada[linha], w = an[[peso_avaliacao]][linha],
           conglom = an$conglom[linha], pais = an$pais[linha])

  # medidas por partição (dispersão entre partições)
  por_part <- cv$pred |>
    mutate(y = an$nunca_rastreada[linha], w = an[[peso_avaliacao]][linha]) |>
    group_by(cenario, modelo, repeticao, particao) |>
    summarise(as_tibble(as.list(medidas(y, p, w, com_ici = FALSE))), .groups = "drop")

  global <- oof |>
    group_by(cenario, modelo) |>
    group_modify(function(d, ...) {
      m <- medidas(d$y, d$p, d$w)
      ic <- if (B > 0) boot_medidas(d$y, d$p, d$w, d$conglom, B = B) else NULL
      out <- tibble(medida = names(m), estimativa = as.numeric(m))
      if (!is.null(ic)) out <- left_join(out, tibble(medida = rownames(ic), ic_inf = ic[, 1], ic_sup = ic[, 2]), by = "medida")
      out
    }) |>
    ungroup()
  list(oof = oof, por_particao = por_part, global = global)
}

# ---- Validação interna-externa: um país fora de cada vez ---------------------
rodar_loco <- function(an, preds, modelos = MODELOS, peso = "w_treino", rotulo = "principal") {
  preds_parc <- intersect(preds, PRED_INDIVIDUAIS)
  paises <- levels(droplevels(an$pais))
  res <- list()
  for (j in paises) {
    tr <- filter(an, pais != j); te <- filter(an, pais == j)
    tr$w_treino_fold <- tr[[peso]] / mean(tr[[peso]])
    for (m in modelos) {
      t0 <- Sys.time()
      obj <- ajustar_modelo(m, tr, if (m == "parcimonioso") preds_parc else preds,
                            peso = "w_treino_fold", boot_parc = min(PARC_BOOT, 100))
      res[[length(res) + 1]] <- tibble(cenario = rotulo, modelo = m, pais_fora = j,
                                       linha = which(an$pais == j), p = prever(obj, te))
      message(sprintf("[LOCO %s] %s fora, %-12s %5.1f s", rotulo, j, m,
                      as.numeric(difftime(Sys.time(), t0, units = "secs"))))
    }
  }
  bind_rows(res) |>
    mutate(y = an$nunca_rastreada[linha], w = an$w_dhs[linha], conglom = an$conglom[linha])
}

# Recalibração do intercepto com a prevalência local (conhecida pelo programa)
recalibrar_intercepto <- function(y, p, w) {
  alvo <- sum(w * y) / sum(w)
  f <- function(d) sum(w * plogis(logit(p) + d)) / sum(w) - alvo
  d <- uniroot(f, c(-10, 10))$root
  plogis(logit(p) + d)
}

# Medidas por país + EP por bootstrap de conglomerados (escala da metanálise)
medidas_loco <- function(loco, B = BOOT_PAIS, com_ici = TRUE) {
  loco |>
    group_by(cenario, modelo, pais_fora) |>
    group_modify(function(d, ...) {
      m <- medidas(d$y, d$p, d$w, com_ici = com_ici)   # FALSE: previsoes com poucos valores distintos
      p_rec <- recalibrar_intercepto(d$y, d$p, d$w)
      m_rec <- medidas(d$y, p_rec, d$w, com_ici = FALSE)
      set.seed(SEMENTE)
      ids <- split(seq_len(nrow(d)), d$conglom)
      bt <- replicate(B, {
        idx <- unlist(ids[sample.int(length(ids), length(ids), replace = TRUE)], use.names = FALSE)
        c(logit_auc = logit(auc_w(d$y[idx], d$p[idx], d$w[idx])),
          calib_w(d$y[idx], d$p[idx], d$w[idx]),
          brier = brier_w(d$y[idx], d$p[idx], d$w[idx]))
      })
      tibble(n = m["n"], n_pos = m["n_pos"], n_neg = m["n_neg"], prevalencia = m["prevalencia"],
             auroc = m["auroc"], auprc = m["auprc"], brier = m["brier"],
             brier_escalonado = m["brier_escalonado"],
             intercepto = m["intercepto"], inclinacao = m["inclinacao"], oe = m["oe"], ici = if (com_ici) m["ici"] else NA_real_,
             se_logit_auc = sd(bt["logit_auc", ]), se_inclinacao = sd(bt["inclinacao", ]),
             se_intercepto = sd(bt["intercepto", ]), se_log_oe = sd(log(bt["oe", ])),
             se_brier = sd(bt["brier", ]),
             brier_recalibrado = m_rec["brier"], oe_recalibrado = m_rec["oe"],
             inclinacao_recalibrada = m_rec["inclinacao"])
    }) |>
    ungroup() |>
    mutate(ressalva_auroc = pmin(n_pos, n_neg) < MIN_RASTREADAS)
}

# Intervalo de predição de 95% de uma metanálise de efeitos aleatórios (Higgins, Thompson e Spiegelhalter 2009):
# estimativa +/- t(K-2) * raiz(EP^2 + tau^2). Com poucos países o quantil normal dá cobertura abaixo da nominal
# (Partlett e Riley 2017; Mátrai et al. 2024), por isso usa-se t com K-2 graus de liberdade. Com K <= 2 não há intervalo.
ip_predicao <- function(f, nivel = 0.95) {
  gl <- f$k - 2
  if (gl < 1) return(list(lb = NA_real_, ub = NA_real_))
  est <- as.numeric(f$beta[1]); ep <- sqrt(as.numeric(f$se)^2 + f$tau2)
  q <- qt(1 - (1 - nivel) / 2, df = gl)
  list(lb = est - q * ep, ub = est + q * ep)
}

# Metanálise de efeitos aleatórios (REML); IC da média pelo quantil normal e intervalo de predição de 95% com t(K-2)
meta_loco <- function(por_pais, excluir_ressalva = FALSE) {
  d0 <- if (excluir_ressalva) filter(por_pais, !ressalva_auroc) else por_pais
  specs <- list(
    auroc      = list(yi = ~ logit(auroc), se = "se_logit_auc", inv = plogis),
    inclinacao = list(yi = ~ inclinacao,   se = "se_inclinacao", inv = identity),
    intercepto = list(yi = ~ intercepto,   se = "se_intercepto", inv = identity),
    oe         = list(yi = ~ log(oe),      se = "se_log_oe",     inv = exp),
    brier      = list(yi = ~ brier,        se = "se_brier",      inv = identity))
  d0 |>
    group_by(cenario, modelo) |>
    group_modify(function(d, ...) {
      purrr::imap_dfr(specs, function(s, nome) {
        yi <- eval(s$yi[[2]], d); sei <- d[[s$se]]
        ok <- is.finite(yi) & is.finite(sei) & sei > 0
        f <- tryCatch(metafor::rma(yi = yi[ok], sei = sei[ok], method = "REML"), error = function(e) NULL)
        if (is.null(f)) return(tibble(medida = nome))
        pr <- predict(f); ip <- ip_predicao(f)
        tibble(medida = nome, k = sum(ok), estimativa = s$inv(pr$pred),
               ic_inf = s$inv(pr$ci.lb), ic_sup = s$inv(pr$ci.ub),
               ip_inf = s$inv(ip$lb), ip_sup = s$inv(ip$ub),
               tau2 = f$tau2, i2 = f$I2)
      })
    }) |>
    ungroup() |>
    mutate(excluiu_paises_com_ressalva = excluir_ressalva)
}

# Metanálise da prevalência de nunca rastreio (logit, REML); IC normal e intervalo de predição com t(K-2)
meta_prevalencia <- function(prev_pais) {
  pp <- dplyr::filter(prev_pais, pais != "Total")
  yi  <- qlogis(pp$prev_nunca / 100)
  sei <- (qlogis(pp$ic_sup / 100) - qlogis(pp$ic_inf / 100)) / (2 * 1.96)
  rm_ <- metafor::rma(yi, sei = sei, method = "REML")
  ip  <- ip_predicao(rm_)
  tibble(k = rm_$k, prev_combinada = 100 * plogis(rm_$beta[1]),
         ic_inf = 100 * plogis(rm_$ci.lb), ic_sup = 100 * plogis(rm_$ci.ub),
         ip_inf = 100 * plogis(ip$lb), ip_sup = 100 * plogis(ip$ub),
         I2 = rm_$I2, tau2 = rm_$tau2, Q = rm_$QE, p_Q = rm_$QEp,
         prev_min = min(pp$prev_nunca), prev_max = max(pp$prev_nunca))
}
