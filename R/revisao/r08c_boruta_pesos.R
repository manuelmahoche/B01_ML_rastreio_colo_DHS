# r08c_boruta_pesos.R | verificação do Boruta em bootstrap: as mesmas amostras de conglomerados de r08,
# mas com cada mulher UMA vez e a multiplicidade passada como peso (sem linhas duplicadas, que as
# variáveis reais podem memorizar e as variáveis sombra, permutadas linha a linha, não).
# Uso: Rscript r08c_boruta_pesos.R <primeira> <ultima>
RAIZ <- here::here()
source(file.path(RAIZ, "R", "00_config.R")); source(file.path(RAIZ, "R", "revisao", "r00_resumo.R"))
txt <- readLines(file.path(RAIZ, "R", "revisao", "r08_estabilidade.R"))
eval(parse(text = txt[grep("^motor_lgb", txt):(grep("^um_boruta", txt) - 1)]))
N_THREADS <- 2L; a <- as.integer(commandArgs(TRUE)); AN <- dados_de("principal"); preds <- intersect(preditores_para("primario"), PRED_INDIVIDUAIS)
for (b in seq(a[1], a[2])) {
  arq <- file.path(DIR_MOD, "cache", paste0("r08c_", b, ".rds")); if (file.exists(arq)) next
  set.seed(2025 + b)  # mesmo sorteio de r08
  cl <- unique(AN[c("pais", "conglom")])
  sel <- unlist(lapply(split(cl$conglom, droplevels(cl$pais)), function(u) sample(u, length(u), replace = TRUE)))
  m <- table(sel)[as.character(AN$conglom)]; m <- ifelse(is.na(m), 0, as.numeric(m)); d <- AN[m > 0, ]; w <- d$w_treino * m[m > 0]
  X <- as.data.frame(d[preds]); for (v in preds) if (is.factor(X[[v]])) X[[v]] <- droplevels(X[[v]])
  set.seed(SEMENTE + b); t0 <- Sys.time()
  bo <- Boruta::Boruta(x = X, y = factor(d$nunca_rastreada, levels = c(0, 1)), getImp = motor_lgb(w / mean(w)), maxRuns = 200, doTrace = 0)
  saveRDS(tibble(variavel = names(bo$finalDecision), decisao = as.character(bo$finalDecision), b = b, execucoes = nrow(bo$ImpHistory)), arq)
  message(b, ": confirmadas ", sum(bo$finalDecision == "Confirmed"), " em ", round(difftime(Sys.time(), t0, units = "secs")), " s")
}
r <- bind_rows(lapply(list.files(file.path(DIR_MOD, "cache"), "^r08c_", full.names = TRUE), readRDS))
tab <- r |> group_by(variavel) |> summarise(amostras = n(), freq_confirmada_pesos_pct = 100 * mean(decisao == "Confirmed"), .groups = "drop") |> arrange(desc(freq_confirmada_pesos_pct))
salvar(tab, "T8_boruta_estabilidade_pesos.csv"); print(as.data.frame(tab))
