# r09_equidade.R | análise 9: equidade das previsões entre países do elastic net
# Limiar único (todas as mulheres, peso do esquema principal) que prioriza os 10% e os
# 20% de maior risco. IC 95% por bootstrap de conglomerados estratificado por país
# (2.000 réplicas; limiar fixo). Teste de igualdade da razão O/E entre os grupos de cada
# variável: Wald sobre log(O/E), com a matriz de covariância do bootstrap.
RAIZ <- here::here()
source(file.path(RAIZ, "R", "00_config.R")); source(file.path(RAIZ, "R", "revisao", "r00_resumo.R"))
source(file.path(RAIZ, "R", "revisao", "r00_boot.R"))
suppressMessages({ library(future); library(furrr) })
an <- dados_de("principal"); B <- 2000; M <- multiplicidades(an$conglom, an$pais, B, 2025)
lo <- filter(le_pred("principal", "loco"), modelo == "glmnet") |> arrange(linha); stopifnot(identical(lo$linha, seq_len(nrow(an))))
p <- lo$p; y <- an$nunca_rastreada; w <- an$w_treino; id <- match(an$conglom, rownames(M))
limiar <- function(f) { o <- order(-p); p[o][which(cumsum(w[o]) / sum(w) >= f)[1]] }
L <- c(top10 = limiar(0.10), top20 = limiar(0.20))
grupos <- list(riqueza = paste0("Q", 1:5), escolaridade = c("nenhuma", "primaria", "secundaria_mais"), residencia = c("urbana", "rural"))
g <- bind_rows(lapply(names(grupos), function(v) tibble(variavel = v, grupo = grupos[[v]])))
um <- function(i) {
  idx <- which(as.character(an[[g$variavel[i]]]) == g$grupo[i]); yi <- y[idx]; pi <- p[idx]; wi <- w[idx]; ii <- id[idx]
  pr <- prep_auc(yi, pi); lp <- logit(pi); X <- cbind(1, lp); s10 <- pi >= L[["top10"]]; s20 <- pi >= L[["top20"]]
  est <- function(mult) {
    ww <- wi * mult
    sl <- suppressWarnings(glm.fit(X, yi, weights = ww / mean(ww), family = quasibinomial())$coefficients[2])
    sel <- function(s) c(sens = sum(ww[s & yi == 1]) / sum(ww[yi == 1]), vpp = sum(ww[s & yi == 1]) / sum(ww[s]), prioritizada = sum(ww[s]) / sum(ww))
    c(prevalencia = sum(ww * yi) / sum(ww), auroc = auc_rapida(pr, ww), oe = sum(ww * yi) / sum(ww * pi), inclinacao = unname(sl),
      top10 = sel(s10), top20 = sel(s20))
  }
  list(n = length(idx), est = est(1), boot = sapply(seq_len(B), function(b) est(M[ii, b])))
}
plan(multisession, workers = 3)
res <- future_map(seq_len(nrow(g)), um, .options = furrr_options(seed = TRUE, scheduling = Inf))
tab <- bind_rows(lapply(seq_len(nrow(g)), function(i) {
  r <- res[[i]]
  tibble(variavel = g$variavel[i], grupo = g$grupo[i], n = r$n, medida = names(r$est), estimativa = r$est,
         ic_inf = apply(r$boot, 1, quantile, .025, na.rm = TRUE), ic_sup = apply(r$boot, 1, quantile, .975, na.rm = TRUE))
}))
salvar(tab, "T9_equidade_subgrupos.csv")
teste <- bind_rows(lapply(names(grupos), function(v) {
  i <- which(g$variavel == v); est <- vapply(res[i], function(r) log(r$est[["oe"]]), 0)
  S <- cov(t(do.call(rbind, lapply(res[i], function(r) log(r$boot["oe", ])))))
  C <- cbind(-1, diag(length(i) - 1)); d <- C %*% est; W <- as.numeric(t(d) %*% solve(C %*% S %*% t(C)) %*% d)
  tibble(variavel = v, estatistica_wald = W, gl = length(i) - 1, p = pchisq(W, length(i) - 1, lower.tail = FALSE),
         oe_min = exp(min(est)), oe_max = exp(max(est)))
}))
salvar(teste, "T9_equidade_teste_OE.csv")
salvar(tibble(limiar = names(L), probabilidade = L), "T9_equidade_limiares.csv")
print(L); print(as.data.frame(tidyr::pivot_wider(select(tab, variavel, grupo, medida, estimativa), names_from = medida, values_from = estimativa)), digits = 3); print(as.data.frame(teste))
sessionInfo()
