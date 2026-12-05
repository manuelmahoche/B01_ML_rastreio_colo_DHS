# r00_boot.R | bootstrap pareado por conglomerado, estratificado por país, com pesos
# Cada réplica sorteia, dentro de cada país, tantos conglomerados quantos existem
# (com reposição); a multiplicidade de cada conglomerado multiplica o peso amostral.
multiplicidades <- function(conglom, pais, B, semente = 2025) {
  set.seed(semente)
  u <- unique(data.frame(conglom = conglom, pais = as.character(pais)))
  grupos <- split(seq_len(nrow(u)), u$pais)
  M <- matrix(0L, nrow(u), B, dimnames = list(u$conglom, NULL))
  for (g in grupos) { n <- length(g); for (b in seq_len(B)) M[g, b] <- tabulate(sample.int(n, n, replace = TRUE), n) }
  M
}
prep_auc <- function(y, p) { o <- order(p); list(o = o, y = y[o], e = which(c(diff(p[o]) != 0, TRUE))) }
auc_rapida <- function(pr, w) {
  wo <- w[pr$o]; cp <- cumsum(wo * pr$y)[pr$e]; cn <- cumsum(wo * (1 - pr$y))[pr$e]
  sp <- diff(c(0, cp)); sn <- diff(c(0, cn)); L <- length(cn)
  sum(sp * (cn - 0.5 * sn)) / (cp[L] * cn[L])
}
boot_auc <- function(y, p, w, conglom, M) {
  id <- match(conglom, rownames(M)); pr <- prep_auc(y, p)
  list(est = auc_rapida(pr, w), boot = vapply(seq_len(ncol(M)), function(b) auc_rapida(pr, w * M[id, b]), 0))
}
