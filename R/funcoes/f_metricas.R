# =============================================================================
# f_metricas.R | medidas de desempenho ponderadas
# y = 1 para a classe positiva (nunca rastreada); p = probabilidade prevista
# =============================================================================

logit <- function(p, eps = 1e-6) qlogis(pmin(pmax(p, eps), 1 - eps))

# AUROC ponderada (estatística de Mann-Whitney com pesos; empates valem 1/2)
auc_w <- function(y, p, w = rep(1, length(y))) {
  o <- order(p); y <- y[o]; p <- p[o]; w <- w[o]
  wp <- w * (y == 1); wn <- w * (y == 0)
  grp <- cumsum(c(TRUE, diff(p) != 0))
  sp <- rowsum(wp, grp)[, 1]; sn <- rowsum(wn, grp)[, 1]
  neg_abaixo <- cumsum(sn) - sn
  sum(sp * (neg_abaixo + 0.5 * sn)) / (sum(wp) * sum(wn))
}

# AUPRC ponderada (precisão média); referência sem modelo = prevalência
auprc_w <- function(y, p, w = rep(1, length(y))) {
  o <- order(-p); y <- y[o]; w <- w[o]; p <- p[o]
  grp <- cumsum(c(TRUE, diff(p) != 0))
  tp <- cumsum(rowsum(w * y, grp)[, 1]); fp <- cumsum(rowsum(w * (1 - y), grp)[, 1])
  prec <- tp / (tp + fp); rec <- tp / sum(w * y)
  sum(diff(c(0, rec)) * prec)
}

brier_w <- function(y, p, w = rep(1, length(y))) sum(w * (y - p)^2) / sum(w)

calib_w <- function(y, p, w = rep(1, length(y))) {
  w <- w / mean(w); lp <- logit(p)
  intercepto <- suppressWarnings(coef(glm(y ~ 1, offset = lp, weights = w, family = quasibinomial()))[1])
  inclinacao <- suppressWarnings(coef(glm(y ~ lp, weights = w, family = quasibinomial()))[2])
  c(intercepto = unname(intercepto), inclinacao = unname(inclinacao),
    oe = sum(w * y) / sum(w * p))
}

# Curva de calibração suavizada (GAM) e índice integrado de calibração (ICI)
curva_calib <- function(y, p, w = rep(1, length(y)), n_grade = 100) {
  df <- data.frame(y = y, lp = logit(p), w = w / mean(w))
  fit <- mgcv::gam(y ~ s(lp, k = 10), family = quasibinomial(), weights = w, data = df)
  obs <- as.numeric(predict(fit, type = "response"))
  ici <- sum(df$w * abs(p - obs)) / sum(df$w)
  grade <- data.frame(lp = seq(quantile(df$lp, 0.01), quantile(df$lp, 0.99), length.out = n_grade))
  grade$prevista <- plogis(grade$lp)
  grade$observada <- as.numeric(predict(fit, grade, type = "response"))
  list(ici = ici, curva = grade[, c("prevista", "observada")])
}

# Conjunto de medidas para um vetor de previsões
medidas <- function(y, p, w = rep(1, length(y)), com_ici = TRUE) {
  prev <- sum(w * y) / sum(w)
  b <- brier_w(y, p, w)
  out <- c(
    n = length(y), n_pos = sum(y == 1), n_neg = sum(y == 0),
    prevalencia = prev,
    auroc = auc_w(y, p, w), auprc = auprc_w(y, p, w),
    brier = b, brier_escalonado = 1 - b / (prev * (1 - prev)),
    calib_w(y, p, w))
  if (com_ici) out <- c(out, ici = curva_calib(y, p, w)$ici)
  out
}

# IC 95% por bootstrap de conglomerados (percentil)
boot_medidas <- function(y, p, w, conglom, B = BOOT_IC, semente = SEMENTE) {
  set.seed(semente)
  ids <- split(seq_along(y), conglom)
  k <- length(ids)
  res <- replicate(B, {
    idx <- unlist(ids[sample.int(k, k, replace = TRUE)], use.names = FALSE)
    medidas(y[idx], p[idx], w[idx], com_ici = FALSE)[c("auroc", "auprc", "brier", "brier_escalonado", "intercepto", "inclinacao", "oe")]
  })
  t(apply(res, 1, quantile, c(0.025, 0.975), na.rm = TRUE))
}

# Benefício líquido (curva de decisão). Classe positiva = nunca rastreada:
# "tratar" = oferecer rastreio ativo / priorizar a mulher.
beneficio_liquido <- function(y, p, w = rep(1, length(y)), limiares = LIMIARES_DCA) {
  W <- sum(w); prev <- sum(w * y) / W
  purrr::map_dfr(limiares, function(t) {
    pos <- p >= t; odds <- t / (1 - t)
    tibble(limiar = t,
           nb_modelo  = (sum(w[pos & y == 1]) - sum(w[pos & y == 0]) * odds) / W,
           nb_todas   = prev - (1 - prev) * odds,
           nb_nenhuma = 0)
  })
}

# Proporção das nunca rastreadas captadas ao priorizar o topo k% de risco
captura_topo <- function(y, p, w = rep(1, length(y)), fracoes = TOP_CAPTURA) {
  o <- order(-p); cw <- cumsum(w[o]) / sum(w)
  purrr::map_dfr(fracoes, function(f) {
    sel <- o[cw <= f]
    tibble(fracao_priorizada = f,
           captura = sum(w[sel] * y[sel]) / sum(w * y),
           ppv = sum(w[sel] * y[sel]) / sum(w[sel]))
  })
}

# Sensibilidade, especificidade, VPP e VPN em um limiar
classificacao <- function(y, p, w, limiar) {
  pos <- p >= limiar
  tp <- sum(w[pos & y == 1]); fp <- sum(w[pos & y == 0])
  fn <- sum(w[!pos & y == 1]); tn <- sum(w[!pos & y == 0])
  c(limiar = limiar, sensibilidade = tp / (tp + fn), especificidade = tn / (tn + fp),
    vpp = tp / (tp + fp), vpn = tn / (tn + fn))
}

# Acurácia e F1 só para comparação com a literatura (material suplementar)
acc_f1 <- function(y, p, w, limiar = 0.5) {
  pos <- p >= limiar
  tp <- sum(w[pos & y == 1]); fp <- sum(w[pos & y == 0]); fn <- sum(w[!pos & y == 1])
  c(acuracia = sum(w[pos == (y == 1)]) / sum(w), f1 = 2 * tp / (2 * tp + fp + fn))
}

# ---- Tamanho de amostra: critérios de Riley et al. (BMJ 2020;368:m441) -------
riley_n <- function(p_param, prev, r2cs = NULL, frac_max = 0.15, S = 0.9, delta = 0.05, margem = 0.05) {
  max_r2 <- 1 - (prev^prev * (1 - prev)^(1 - prev))^2
  if (is.null(r2cs)) r2cs <- frac_max * max_r2
  n1 <- p_param / ((S - 1) * log(1 - r2cs / S))
  S2 <- r2cs / (r2cs + delta * max_r2)
  n2 <- p_param / ((S2 - 1) * log(1 - r2cs / S2))
  n3 <- (qnorm(0.975) / margem)^2 * prev * (1 - prev)
  tibble(parametros = p_param, prevalencia = prev, r2cs_antecipado = r2cs,
         max_r2cs = max_r2, n_crit1_encolhimento = ceiling(n1),
         n_crit2_otimismo = ceiling(n2), n_crit3_intercepto = ceiling(n3),
         n_minimo = ceiling(max(n1, n2, n3)),
         eventos_minimos = ceiling(max(n1, n2, n3) * min(prev, 1 - prev)))
}
