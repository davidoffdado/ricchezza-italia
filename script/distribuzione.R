# Ricostruisce la distribuzione dei redditi di un territorio da poche fasce (persone e reddito per fascia).
# Dentro ogni fascia larga si parte dalla forma NAZIONALE (classi fini del MEF) e la si inclina con pesi
# esponenziali finché la media della fascia coincide con quella del territorio. La fascia aperta (oltre 120 mila)
# è una Pareto con alpha = m / (m - 120000), che rispetta la media osservata.
# Tutto in forma chiusa. Le stesse formule, in JavaScript, stanno in docs/js/distribuzione.js.

# Forma nazionale: legge le classi fini di un anno e dà i tratti uniformi (lo, hi), la quota s e la fascia larga di cui fanno parte.
forma_nazionale <- function(file, tagli) {
  x <- strsplit(readLines(file, encoding = "UTF-8", warn = FALSE), ";")
  x <- x[lengths(x) > 5]; cod <- trimws(sapply(x, `[`, 2)); ok <- grepl("^[0-9]+-[0-9]+$", cod)
  nn <- function(v) as.numeric(gsub(",", ".", gsub(".", "", trimws(v), fixed = TRUE)))
  e <- do.call(rbind, strsplit(cod[ok], "-")); a <- as.numeric(e[, 1]); b <- as.numeric(e[, 2])
  f <- nn(sapply(x[ok], `[`, 3)); y <- nn(sapply(x[ok], `[`, 5)) * 1000
  t <- b <= max(tagli); a <- a[t]; b <- b[t]; f <- f[t]; m <- pmin(pmax(y[t] / f, a + 1), b - 1)
  q <- (b - m) / (b - a)
  g <- data.frame(fascia = rep(findInterval(a, tagli), each = 2), lo = c(rbind(a, m)), hi = c(rbind(m, b)), s = c(rbind(f * q, f * (1 - q))))
  stopifnot(all(tagli[-1] %in% b))
  g$s <- g$s / ave(g$s, g$fascia, FUN = sum); g
}
inclina <- function(m, x, s) {           # pesi s*exp(l*x) con media m, per ogni riga: bisezione su l
  m <- pmin(pmax(m, min(x) * 1.001 + 1e-9), max(x) * .999); z <- (x - min(x)) / diff(range(x)); mz <- (m - min(x)) / diff(range(x))
  a <- rep(-200, length(m)); b <- -a
  for (i in 1:50) { l <- (a + b) / 2; W <- exp(outer(l, z) - pmax(l, 0)) * rep(s, each = length(m))
    su <- as.vector(W %*% z) / rowSums(W) > mz; b[su] <- l[su]; a[!su] <- l[!su] }
  W / rowSums(W)
}
distribuzione <- function(zeri, F, Y, tagli, forma, p = c(.1, .25, .5, .75, .9, .95, .99)) {
  F <- as.matrix(F); Y <- as.matrix(Y); U <- nrow(F); K <- ncol(F)
  N <- zeri + rowSums(F); M <- ifelse(F > 0, Y / F, 0)
  mid <- (forma$lo + forma$hi) / 2
  w <- matrix(0, U, nrow(forma))
  for (k in seq_len(K - 1)) {
    j <- which(forma$fascia == k)
    w[, j] <- F[, k] * inclina(ifelse(F[, k] > 0, M[, k], sum(forma$s[j] * mid[j])), mid[j], forma$s[j])
  }
  w <- cbind(zeri, w) / N; lo <- c(0, forma$lo); hi <- c(0, forma$hi); S <- length(lo)
  xm <- tagli[K]; ft <- F[, K] / N; mt <- pmax(M[, K], xm * 1.0001); al <- mt / (mt - xm)
  redd <- sweep(w, 2, (lo + hi) / 2, `*`); media <- rowSums(redd) + ft * mt
  cum <- function(X) { for (j in seq_len(ncol(X))[-1]) X[, j] <- X[, j] + X[, j - 1]; cbind(0, X) }
  cw <- cum(w); cy <- cum(redd)
  area <- rowSums(cy[, 1:S, drop = FALSE] * w + sweep(w^2, 2, lo / 2 + (hi - lo) / 6, `*`)) +
    cy[, S + 1] * ft + ft^2 * mt * (1 - 1 / (2 - 1 / al))
  Q <- L <- matrix(NA_real_, U, length(p))
  for (j in seq_along(p)) {
    alto <- p[j] > cw[, S + 1]; s <- pmin(pmax(rowSums(cw < p[j]), 1), S); i <- cbind(seq_len(U), s); d <- p[j] - cw[i]
    q <- lo[s] + ifelse(w[i] > 0, d / w[i], 0) * (hi[s] - lo[s]); u <- pmin((p[j] - cw[, S + 1]) / ft, 1 - 1e-12); u[!alto] <- 0
    Q[, j] <- ifelse(alto, xm * (1 - u)^(-1 / al), q)
    L[, j] <- ifelse(alto, cy[, S + 1] + ft * mt * (1 - (1 - u)^(1 - 1 / al)), cy[i] + d * (lo[s] + q) / 2) / media
  }
  colnames(Q) <- paste0("p", 100 * p); colnames(L) <- paste0("l", 100 * p)
  list(n = N, media = media, gini = 1 - 2 * area / media, Q = Q, L = L)
}
