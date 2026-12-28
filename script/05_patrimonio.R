# Patrimonio netto delle famiglie: BCE (Italia, trimestrale) e Banca d'Italia, indagine SHIW (aree e regioni).
# Uso: Rscript script/05_patrimonio.R
suppressPackageStartupMessages(library(data.table)); setDTthreads(2)

# ---- BCE, conti distributivi della ricchezza ----
b <- fread("dati_grezzi/dwa/dwa_italia.csv")[, .(strumento = INSTR_ASSET, voce = ACCOUNT_ENTRY, gruppo = DWA_GRP, unita = UNIT_MEASURE, trim = TIME_PERIOD, valore = OBS_VALUE)]
fwrite(b[strumento == "NWA"], "dati/bce_patrimonio_netto.csv")
fwrite(b[unita == "EUR" & gruppo %in% c("B50", "D6", "D7", "D8", "D9", "D10", "_Z")], "dati/bce_composizione.csv")
cat("BCE:", b[, min(trim)], "-", b[, max(trim)], "\n")
print(b[strumento == "NWA" & trim == max(trim) & unita %in% c("GI", "PT", "EUR_MD", "EUR_MN")])
print(dcast(b[unita == "EUR" & trim == max(trim) & gruppo %in% c("B50", "D10", "_Z")], strumento + voce ~ gruppo, value.var = "valore"))

# ---- SHIW, archivio storico ----
rd <- "dati_grezzi/shiw/storico/CSV/"; ch <- c("NQUEST", "ANNO")
w <- fread(paste0(rd, "ricf.csv")); setnames(w, toupper(names(w)))
co <- unique(fread(paste0(rd, "comp.csv"), select = c(ch, "IREG", "AREA5")), by = ch)
p <- fread(paste0(rd, "peso.csv")); y <- fread(paste0(rd, "rfam.csv"), select = c(ch, "Y"))
defl <- fread(paste0(rd, "defl.csv"))
stopifnot(!anyDuplicated(w, by = ch), !anyDuplicated(p, by = ch))
d <- merge(merge(merge(w[!is.na(W), c(ch, "W", "AR1", "AF", "PF"), with = FALSE], co, by = ch), p, by = ch), y, by = ch)
d[, W := W * defl$RIVAL[match(ANNO, defl$Anno)]][, Y := Y * defl$RIVAL[match(ANNO, defl$Anno)]]   # euro 2022

stat <- function(x, w) {
  o <- order(x); x <- x[o]; w <- w[o] / sum(w); cw <- cumsum(w); mu <- sum(w * x); L <- cumsum(w * x) / mu
  q <- function(p) x[which(cw >= p)[1]]; lp <- function(p) approx(c(0, cw), c(0, L), p, ties = "ordered")$y
  L0 <- c(0, L[-length(L)])
  c(media = mu, mediana = q(.5), p10 = q(.1), p90 = q(.9), gini = 1 - sum(w * (L + L0)), quota50 = lp(.5), quota10 = 1 - lp(.9), negativi = sum(w[x <= 0]))
}
conta <- function(dt, B = 300) {        # intervalli al 90%: bootstrap semplice sulle famiglie
  s <- stat(dt$W, dt$PESO); n <- nrow(dt)
  bb <- replicate(B, { i <- sample.int(n, n, TRUE); stat(dt$W[i], dt$PESO[i]) })
  ic <- apply(bb, 1, quantile, c(.05, .95))
  data.table(n = n, indice = names(s), valore = s, basso = ic[1, ], alto = ic[2, ])
}
set.seed(1)
aree <- c("Nord-ovest", "Nord-est", "Centro", "Sud", "Isole")
d[, area := aree[AREA5]]
out <- rbind(d[, conta(.SD, 200), by = .(anno = ANNO)][, luogo := "Italia"], d[, conta(.SD, 200), by = .(anno = ANNO, luogo = area)], use.names = TRUE)
# regioni: due indagini insieme (2020 e 2022), in euro 2022; ogni anno pesa uguale
reg <- c("Piemonte", "Valle d'Aosta", "Lombardia", "Trentino-Alto Adige", "Veneto", "Friuli-Venezia Giulia", "Liguria", "Emilia-Romagna", "Toscana", "Umbria",
  "Marche", "Lazio", "Abruzzo", "Molise", "Campania", "Puglia", "Basilicata", "Calabria", "Sicilia", "Sardegna")
z <- d[ANNO %in% c(2020, 2022)][, PESO := PESO / sum(PESO), by = ANNO]
rg <- z[, conta(.SD, 500), by = .(cod = IREG)][, luogo := reg[cod]][order(cod)]
fwrite(out, "dati/shiw_patrimonio_aree.csv"); fwrite(rg, "dati/shiw_patrimonio_regioni.csv")
print(dcast(out[luogo == "Italia"], anno + n ~ indice, value.var = "valore"), digits = 3)
print(dcast(out[anno == 2022], luogo + n ~ indice, value.var = "valore"), digits = 3)
print(rg[indice %in% c("mediana", "gini"), .(luogo, n, indice, valore = signif(valore, 3), basso = signif(basso, 3), alto = signif(alto, 3))][order(indice, -valore)], nrows = 50)
# incrocio: quante famiglie del 10% più ricco per patrimonio stanno anche nel 10% più ricco per reddito
rk <- function(x, w) { o <- order(x); r <- numeric(length(x)); r[o] <- cumsum(w[o]) / sum(w); r }
v <- d[ANNO == 2022][, `:=`(rw = rk(W, PESO), ry = rk(Y, PESO))]
cat("2022: del 10% più ricco per patrimonio, nel 10% per reddito:", v[rw > .9, weighted.mean(ry > .9, PESO)], "\n")
fwrite(v[, .(peso = sum(PESO) / sum(v$PESO)), by = .(q_patr = pmin(ceiling(rw * 5), 5), q_redd = pmin(ceiling(ry * 5), 5))][order(q_patr, q_redd)], "dati/shiw_incrocio_quinti_2022.csv")
