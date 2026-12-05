# =============================================================================
# f_modelos.R | ajuste e previsão com interface única para todos os algoritmos
# Todos os ajustes usam pesos de importância (coluna de peso escolhida) e
# partições internas agrupadas por conglomerado para ajuste de hiperparâmetros.
# =============================================================================

# Partições agrupadas: mulheres do mesmo conglomerado ficam na mesma partição
folds_grupo <- function(grupo, v, semente = SEMENTE) {
  set.seed(semente)
  u <- unique(grupo)
  f <- sample(rep_len(seq_len(v), length(u)))
  f[match(grupo, u)]
}

logloss_w <- function(y, p, w) {
  p <- pmin(pmax(p, 1e-12), 1 - 1e-12)
  -sum(w * (y * log(p) + (1 - y) * log(1 - p))) / sum(w)
}

# ---- Matriz de desenho (one-hot + splines de idade) -------------------------
preparar_desenho <- function(treino, preds, splines_idade = TRUE) {
  niveis <- lapply(treino[preds], function(x) if (is.factor(x)) levels(droplevels(x)) else NULL)
  ns_obj <- NULL
  if (splines_idade && "idade" %in% preds) {
    ns_obj <- splines::ns(treino$idade, df = 3)
  }
  list(preds = preds, niveis = niveis[!vapply(niveis, is.null, logical(1))],
       ns = if (is.null(ns_obj)) NULL else attributes(ns_obj)[c("knots", "Boundary.knots")])
}

aplicar_desenho <- function(des, dados) {
  cols <- list()
  for (v in des$preds) {
    x <- dados[[v]]
    if (v %in% names(des$niveis)) {
      lv <- des$niveis[[v]]
      x <- factor(as.character(x), levels = lv)
      # referência = primeiro nível; níveis novos viram zeros em todas as dummies
      for (l in lv[-1]) cols[[paste0(v, "__", l)]] <- as.numeric(!is.na(x) & x == l)
    } else if (v == "idade" && !is.null(des$ns)) {
      b <- splines::ns(pmin(pmax(x, des$ns$Boundary.knots[1]), des$ns$Boundary.knots[2]),
                       knots = des$ns$knots, Boundary.knots = des$ns$Boundary.knots)
      for (j in seq_len(ncol(b))) cols[[paste0("idade__ns", j)]] <- b[, j]
    } else {
      cols[[v]] <- as.numeric(x)
    }
  }
  m <- do.call(cbind, cols)
  colnames(m) <- names(cols)
  m
}

# Nome da variável original a partir da coluna da matriz
variavel_origem <- function(colunas) sub("__.*$", "", colunas)

# ---- Ajuste -----------------------------------------------------------------
ajustar_modelo <- function(tipo, treino, preds, peso = "w_treino", y = "nunca_rastreada",
                           semente = SEMENTE, boot_parc = PARC_BOOT) {
  yv <- treino[[y]]; wv <- treino[[peso]] / mean(treino[[peso]])
  fid <- folds_grupo(treino$conglom, CV_INTERNA, semente)

  switch(tipo,
    glmnet = {
      des <- preparar_desenho(treino, preds, splines_idade = TRUE)
      X <- aplicar_desenho(des, treino)
      ajustes <- lapply(GRADE_GLMNET, function(a)
        glmnet::cv.glmnet(X, yv, weights = wv, family = "binomial", alpha = a,
                          foldid = fid, type.measure = "deviance"))
      melhor <- which.min(vapply(ajustes, function(f) min(f$cvm), numeric(1)))
      list(tipo = tipo, des = des, fit = ajustes[[melhor]],
           hiper = c(alpha = GRADE_GLMNET[melhor], lambda = ajustes[[melhor]]$lambda.min))
    },

    ranger = {
      df <- treino[c(preds, y)]; df[[y]] <- factor(df[[y]], levels = c(0, 1))
      p <- length(preds)
      perdas <- apply(GRADE_RANGER, 1, function(g) {
        pred <- numeric(nrow(df))
        for (k in seq_len(CV_INTERNA)) {
          tr <- fid != k
          f <- ranger::ranger(dependent.variable.name = y, data = df[tr, ], probability = TRUE,
                              num.trees = 300, mtry = max(1, floor(g["mtry_frac"] * p)),
                              min.node.size = g["min.node.size"], case.weights = wv[tr],
                              respect.unordered.factors = "order", num.threads = N_THREADS,
                              seed = semente)
          pred[!tr] <- predict(f, df[!tr, ], num.threads = N_THREADS)$predictions[, "1"]
        }
        logloss_w(yv, pred, wv)
      })
      g <- GRADE_RANGER[which.min(perdas), ]
      fit <- ranger::ranger(dependent.variable.name = y, data = df, probability = TRUE,
                            num.trees = RANGER_ARVORES, mtry = max(1, floor(g$mtry_frac * p)),
                            min.node.size = g$min.node.size, case.weights = wv,
                            respect.unordered.factors = "order", num.threads = N_THREADS,
                            seed = semente, importance = "none")
      list(tipo = tipo, preds = preds, fit = fit, hiper = unlist(g))
    },

    xgboost = {
      des <- preparar_desenho(treino, preds, splines_idade = FALSE)
      X <- aplicar_desenho(des, treino)
      dm <- xgboost::xgb.DMatrix(X, label = yv, weight = wv)
      folds <- lapply(seq_len(CV_INTERNA), function(k) which(fid == k))
      res <- lapply(seq_len(nrow(GRADE_XGB)), function(i) {
        par <- c(as.list(GRADE_XGB[i, ]), objective = "binary:logistic",
                 eval_metric = "logloss", nthread = N_THREADS)
        set.seed(semente)
        cv <- xgboost::xgb.cv(params = par, data = dm, nrounds = BOOST_MAX_ITER, folds = folds,
                              early_stopping_rounds = 50, verbose = 0)
        # xgboost 1.x guarda best_iteration no objeto; 3.x em cv$early_stop
        bi <- if (!is.null(cv$best_iteration)) cv$best_iteration else cv$early_stop$best_iteration
        list(par = par, n = bi, perda = min(cv$evaluation_log$test_logloss_mean))
      })
      b <- res[[which.min(vapply(res, `[[`, numeric(1), "perda"))]]
      set.seed(semente)
      fit <- xgboost::xgb.train(params = b$par, data = dm, nrounds = b$n, verbose = 0)
      list(tipo = tipo, des = des, fit = fit,
           hiper = c(unlist(b$par[c("max_depth", "eta", "min_child_weight")]), nrounds = b$n))
    },

    lightgbm = {
      des <- preparar_desenho(treino, preds, splines_idade = FALSE)
      X <- aplicar_desenho(des, treino)
      folds <- lapply(seq_len(CV_INTERNA), function(k) which(fid == k))
      res <- lapply(seq_len(nrow(GRADE_LGB)), function(i) {
        par <- c(as.list(GRADE_LGB[i, ]), objective = "binary", metric = "binary_logloss",
                 bagging_freq = 1, num_threads = N_THREADS, verbosity = -1, seed = semente)
        ds <- lightgbm::lgb.Dataset(X, label = yv, weight = wv)
        cv <- lightgbm::lgb.cv(params = par, data = ds, nrounds = BOOST_MAX_ITER, folds = folds,
                               early_stopping_rounds = 50, verbose = -1)
        list(par = par, n = cv$best_iter, perda = cv$best_score)
      })
      b <- res[[which.min(vapply(res, `[[`, numeric(1), "perda"))]]
      ds <- lightgbm::lgb.Dataset(X, label = yv, weight = wv)
      fit <- lightgbm::lgb.train(params = b$par, data = ds, nrounds = b$n, verbose = -1)
      list(tipo = tipo, des = des, fit = fit,
           hiper = c(num_leaves = b$par$num_leaves, nrounds = b$n))
    },

    parcimonioso = {
      sel <- selecao_estabilidade(treino, preds, yv, wv, B = boot_parc, semente = semente)
      vars <- head(sel$variavel, PARC_N_VARS)
      des <- preparar_desenho(treino, vars, splines_idade = TRUE)
      X <- aplicar_desenho(des, treino)
      fit <- suppressWarnings(glm.fit(cbind(1, X), yv, weights = wv, family = binomial()))
      list(tipo = tipo, des = des, coef = setNames(fit$coefficients, c("(Intercept)", colnames(X))),
           vars = vars, estabilidade = sel, hiper = c(n_vars = length(vars)))
    },

    glm_pais = {   # sensibilidade: intercepto aleatório por país (lme4)
      if (!TEM["lme4"]) stop("lme4 não instalado")
      fml <- as.formula(paste(y, "~", paste(preds, collapse = " + "), "+ (1 | pais)"))
      fit <- suppressWarnings(lme4::glmer(fml, data = treino, family = binomial(),
                                          weights = wv, nAGQ = 0))
      list(tipo = tipo, fit = fit, hiper = c())
    },

    stop("Modelo desconhecido: ", tipo)
  )
}

# ---- Previsão ---------------------------------------------------------------
prever <- function(obj, novos) {
  switch(obj$tipo,
    glmnet = as.numeric(predict(obj$fit, aplicar_desenho(obj$des, novos), s = "lambda.min", type = "response")),
    ranger = predict(obj$fit, novos[obj$preds], num.threads = N_THREADS)$predictions[, "1"],
    xgboost = predict(obj$fit, xgboost::xgb.DMatrix(aplicar_desenho(obj$des, novos))),
    lightgbm = predict(obj$fit, aplicar_desenho(obj$des, novos)),
    parcimonioso = {
      X <- cbind(1, aplicar_desenho(obj$des, novos))
      b <- obj$coef; b[is.na(b)] <- 0
      as.numeric(plogis(X %*% b))
    },
    glm_pais = as.numeric(predict(obj$fit, novos, type = "response", re.form = NA)),
    stop("Modelo desconhecido: ", obj$tipo))
}

# ---- Seleção por estabilidade para o modelo parcimonioso ---------------------
# Frequência com que cada VARIÁVEL (qualquer dummy) entra no LASSO (lambda.1se
# da CV agrupada) em amostras bootstrap de conglomerados.
# Desempate: muitas variáveis entram em 100% das réplicas, então a frequência
# sozinha não ordena. A ordem entre elas é a da importância média, a soma dos
# |coeficientes padronizados| (|beta| x desvio-padrão ponderado da coluna) das
# dummies da variável, em média nas réplicas. Sem esse critério, o desempate cairia
# na ordem da lista de candidatas (arrange() é estável).
selecao_estabilidade <- function(treino, preds, yv, wv, B = PARC_BOOT, semente = SEMENTE) {
  des <- preparar_desenho(treino, preds, splines_idade = TRUE)
  X <- aplicar_desenho(des, treino)
  origem <- variavel_origem(colnames(X))
  ord <- unique(origem)
  wn <- wv / sum(wv)
  mx <- colSums(X * wn)
  sdx <- sqrt(pmax(colSums(X^2 * wn) - mx^2, 0))
  fid <- folds_grupo(treino$conglom, CV_INTERNA, semente)
  lam <- glmnet::cv.glmnet(X, yv, weights = wv, family = "binomial", alpha = 1,
                           foldid = fid, type.measure = "deviance")$lambda.1se
  grupos <- split(seq_len(nrow(X)), treino$conglom)
  set.seed(semente)
  res <- vapply(seq_len(B), function(i) {
    idx <- unlist(grupos[sample.int(length(grupos), length(grupos), replace = TRUE)], use.names = FALSE)
    f <- glmnet::glmnet(X[idx, ], yv[idx], weights = wv[idx], family = "binomial",
                        alpha = 1, lambda = lam)
    b <- as.numeric(f$beta[, 1])
    c(as.numeric(tapply(b != 0, origem, any)[ord]), as.numeric(tapply(abs(b) * sdx, origem, sum)[ord]))
  }, numeric(2 * length(ord)))
  k <- length(ord)
  tibble(variavel = ord, frequencia = rowMeans(res[seq_len(k), , drop = FALSE]),
         importancia = rowMeans(res[k + seq_len(k), , drop = FALSE])) |>
    arrange(desc(frequencia), desc(importancia))
}
