# r06_atualizacao_local.R | análise 6: atualização local no país deixado de fora
# (a) sem ajuste; (b) recalibração do intercepto; (c) recalibração logística;
# (d) reestimação do elastic net com amostra local + 12 países. (b)-(d) usam a MESMA
# amostra local (conglomerados inteiros, 5%, 10% e 20% das mulheres, 50 repetições) e
# todas as estratégias são avaliadas no restante do país. Em (d), alpha e lambda são
# os escolhidos na validação entre países para aquele país (sem nova busca).
RAIZ <- here::here()
suppressMessages({ library(future); library(furrr) })
REPS <- 50; FRACS <- c(0.05, 0.10, 0.20); WORKERS <- as.integer(Sys.getenv("R_WORKERS", "3"))

um_pais <- function(j, raiz, reps, fracs) {
  setwd(raiz); suppressMessages(source(file.path(raiz, "R", "00_config.R"))); source(file.path(raiz, "R", "revisao", "r00_resumo.R"))
  arq <- file.path(DIR_MOD, "cache", paste0("r06_", j, ".rds")); if (file.exists(arq)) return(readRDS(arq))
  an <- dados_de("principal"); preds <- preditores_para("primario")
  lo <- readRDS(file.path(DIR_MOD, "cache", paste0("loco_principal_glmnet_", j, ".rds")))
  alpha <- lo$hiper$valor[lo$hiper$parametro == "alpha"]; lambda <- lo$hiper$valor[lo$hiper$parametro == "lambda"]
  loc <- an[lo$pred$linha, ]; p0 <- lo$pred$p; fora <- an[an$pais != j, ]
  cl <- unique(loc$conglom); nj <- table(factor(loc$conglom, cl))
  med <- function(y, p, w) { m <- medidas(y, p, w, com_ici = FALSE); m[c("auroc", "inclinacao", "oe", "brier", "brier_escalonado")] }
  out <- list()
  for (f in fracs) for (r in seq_len(reps)) {
    set.seed(2025 + 1000 * match(j, levels(an$pais)) + 100000 * match(f, fracs) + r)
    ord <- sample(cl); k <- which(cumsum(as.numeric(nj[ord])) >= f * nrow(loc))[1]
    local <- loc$conglom %in% ord[seq_len(k)]; resto <- !local
    y <- loc$nunca_rastreada[local]; w <- loc$w_dhs[local]
    dois <- length(unique(y)) == 2; poucos <- min(sum(y == 0), sum(y == 1)) < 2
    pb <- if (dois) { alvo <- sum(w * y) / sum(w); d <- uniroot(function(d) sum(w * plogis(logit(p0[local]) + d)) / sum(w) - alvo, c(-20, 20))$root; plogis(logit(p0) + d) } else p0
    pc <- if (!poucos) { g <- suppressWarnings(glm(y ~ logit(p0[local]), weights = w / mean(w), family = quasibinomial())); plogis(coef(g)[1] + coef(g)[2] * logit(p0)) } else pb
    tr <- bind_rows(fora, loc[local, ]); tr$w_fold <- tr$w_treino / mean(tr$w_treino)
    des <- preparar_desenho(tr, preds, splines_idade = TRUE)
    fit <- glmnet::glmnet(aplicar_desenho(des, tr), tr$nunca_rastreada, weights = tr$w_fold, family = "binomial", alpha = alpha)
    pd <- as.numeric(predict(fit, aplicar_desenho(des, loc), s = lambda, type = "response"))
    ps <- list(sem_ajuste = p0, recal_intercepto = pb, recal_logistica = as.numeric(pc), reestimacao = pd)
    out[[length(out) + 1]] <- bind_rows(lapply(names(ps), function(s) {
      m <- med(loc$nunca_rastreada[resto], ps[[s]][resto], loc$w_dhs[resto])
      tibble(pais = j, fracao = f, repeticao = r, estrategia = s, n_local = sum(local), n_local_rastreadas = sum(y == 0),
             sem_recalibracao_possivel = s == "recal_logistica" & poucos, medida = names(m), valor = as.numeric(m))
    }))
  }
  res <- bind_rows(out); saveRDS(res, arq); res
}
source(file.path(RAIZ, "R", "00_config.R")); source(file.path(RAIZ, "R", "revisao", "r00_resumo.R"))
an <- dados_de("principal")
plan(multisession, workers = WORKERS)
res <- bind_rows(future_map(levels(droplevels(an$pais)), um_pais, raiz = RAIZ, reps = REPS, fracs = FRACS,
                            .options = furrr_options(seed = TRUE, scheduling = Inf)))
salvar(res, "T6_atualizacao_local_todas_repeticoes.csv")
por_pais <- res |> mutate(v = case_when(medida == "auroc" ~ logit(valor), medida == "oe" ~ log(valor), TRUE ~ valor)) |>
  group_by(pais, fracao, estrategia, medida) |>
  summarise(media_t = mean(v, na.rm = TRUE), dp_t = sd(v, na.rm = TRUE), n_reps = sum(is.finite(v)), media = mean(valor, na.rm = TRUE),
            p2_5 = quantile(valor, .025, na.rm = TRUE), p97_5 = quantile(valor, .975, na.rm = TRUE),
            n_local = mean(n_local), n_local_rastreadas = mean(n_local_rastreadas), .groups = "drop")
salvar(por_pais, "T6_atualizacao_local_por_pais.csv")
# metanálise REML: EP = raiz(EP amostral do país (bootstrap por conglomerado, LOCO)^2 + DP entre repetições^2)
ep <- read.csv(file.path(DIR_OUT, "revisao", "R0_reproducao_loco_por_pais.csv")) |> filter(modelo == "glmnet") |>
  select(pais = pais_fora, auroc = se_logit_auc, inclinacao = se_inclinacao, oe = se_log_oe, brier = se_brier) |>
  tidyr::pivot_longer(-pais, names_to = "medida", values_to = "ep")
meta <- por_pais |> inner_join(ep, by = c("pais", "medida")) |>
  group_by(fracao, estrategia, medida) |> group_modify(function(d, g) {
    se <- sqrt(d$ep^2 + d$dp_t^2); ok <- is.finite(d$media_t) & is.finite(se) & se > 0
    f <- metafor::rma(yi = d$media_t[ok], sei = se[ok], method = "REML", control = list(maxiter = 1000, stepadj = 0.5))
    inv <- switch(g$medida, auroc = plogis, oe = exp, identity); ip <- ip_predicao(f)
    tibble(k = sum(ok), estimativa = inv(as.numeric(f$beta)), ic_inf = inv(f$ci.lb), ic_sup = inv(f$ci.ub), ip_inf = inv(ip$lb), ip_sup = inv(ip$ub), i2 = f$I2)
  }) |> ungroup()
salvar(meta, "T6_atualizacao_local_metanalise.csv")
rot <- c(sem_ajuste = "No update", recal_intercepto = "Intercept update", recal_logistica = "Logistic recalibration", reestimacao = "Refit with local data")
lab <- c(auroc = "AUROC", inclinacao = "Calibration slope", oe = "O/E ratio", brier = "Brier score")
g <- meta |> mutate(estrategia = factor(rot[estrategia], rot), medida = factor(lab[medida], lab)) |>
  ggplot(aes(100 * fracao, estimativa, colour = estrategia)) + geom_line(position = position_dodge(1.2)) +
  geom_pointrange(aes(ymin = ic_inf, ymax = ic_sup), position = position_dodge(1.2), size = 0.3) +
  facet_wrap(~ medida, scales = "free_y") + scale_x_continuous(breaks = c(5, 10, 20)) +
  labs(x = "Local sample from the new country (%)", y = "Meta-analytic estimate (95% CI)", colour = NULL) +
  theme_minimal(base_size = 10) + theme(legend.position = "bottom")
ggsave(file.path(DIR_OUT, "revisao", "F6_atualizacao_local.png"), g, width = 7, height = 5.5, dpi = 300, bg = "white")
print(as.data.frame(meta), digits = 3)
sessionInfo()
