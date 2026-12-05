# r01_ajustes.R | todos os ajustes da revisão: principal (reprodução), análises 1, 2 e 5
RAIZ <- here::here(); TH <- 8L
source(file.path(RAIZ, "R", "revisao", "r00_tarefas.R"))
suppressMessages({ library(future); library(furrr) })
carregar_ambiente(RAIZ, TH)
paises <- levels(droplevels(AN$pais))

lista <- c(
  tarefas_loco("principal", MODELOS, paises),                       # reprodução da LOCO
  tarefas_cv("principal", MODELOS),                                 # reprodução da CV (5 x 3)
  tarefas_cv("cluster_treino", c("glmnet", "xgboost")),             # análise 1(b)
  tarefas_loco("cluster_treino", c("glmnet", "xgboost"), paises),
  tarefas_cv("sem_cluster", c("glmnet", "xgboost")),                # referência: sem contextuais
  tarefas_loco("sem_cluster", c("glmnet", "xgboost"), paises),
  tarefas_loco("sem_CD", MODELOS, setdiff(paises, "CD")),           # análise 5
  tarefas_cv("aninhada5", MODELOS, reps = 1, cv_interna = 5L))      # análise 2

rodar_um <- function(t, raiz, th) {
  tryCatch({ source(file.path(raiz, "R", "revisao", "r00_tarefas.R")); executar(t, raiz, th) },
           error = function(e) paste("ERRO", t$id, conditionMessage(e)))
}
# Agendamento por tipo de modelo (medido neste computador, 8 núcleos e 8 GB):
#   glmnet e parcimonioso usam 1 núcleo           -> 4 processos x 1 thread
#   xgboost e lightgbm ganham pouco com threads   -> 4 processos x 2 threads
#   ranger gasta muita memória e escala bem       -> 1 de cada vez x 8 threads
falta <- Filter(function(t) !file.exists(file.path(DIR_MOD, "cache", paste0(t$id, ".rds"))), lista)
falta <- falta[order(vapply(falta, function(t) t$cenario == "sem_cluster", TRUE))]
tipo <- vapply(falta, function(t) t$modelo, "")
fases <- list(list(m = c("glmnet", "parcimonioso"), w = 4L, th = 1L), list(m = c("xgboost", "lightgbm"), w = 4L, th = 2L), list(m = "ranger", w = 1L, th = 8L))
message(length(lista), " ajustes; ", length(falta), " por fazer")
t0 <- Sys.time(); res <- list()
for (f in fases) {
  x <- falta[tipo %in% f$m]; if (!length(x)) next
  t1 <- Sys.time()
  if (f$w > 1) { plan(multisession, workers = f$w)
    res <- c(res, future_map(x, rodar_um, raiz = RAIZ, th = f$th, .options = furrr_options(seed = TRUE, scheduling = Inf)))
    plan(sequential)
  } else { assign("N_THREADS", f$th, envir = globalenv()); res <- c(res, lapply(x, function(t) tryCatch(executar(t, RAIZ, f$th), error = function(e) paste("ERRO", t$id, conditionMessage(e))))) }
  message("Fase ", paste(f$m, collapse = "+"), ": ", length(x), " ajustes em ", round(difftime(Sys.time(), t1, units = "mins"), 1), " min")
}
erros <- grep("^ERRO", unlist(res), value = TRUE)
if (length(erros)) print(erros)
message("Ajustes concluídos em ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min; erros: ", length(erros))
