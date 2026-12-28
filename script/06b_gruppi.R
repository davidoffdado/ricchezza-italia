# Differenze fra gruppi: genere, età, lavoro, casa, istruzione; composizione del patrimonio. -> docs/dati/gruppi.js
# In fondo: verifica indipendente del metodo dei comuni sulle classi fini regionali -> dati/verifica_regioni.csv
# Uso: Rscript script/06b_gruppi.R   (dopo 04 e 05)
suppressPackageStartupMessages({library(data.table); library(jsonlite)}); source("script/distribuzione.R")
tagli <- c(0, 10000, 15000, 26000, 55000, 75000, 120000)
nn <- function(v) as.numeric(gsub(",", ".", gsub(".", "", trimws(v), fixed = TRUE)))
buchi <- NULL
leggi <- function(t, a) { a0 <- a
  x <- read.csv2(sprintf("dati_grezzi/mef_classi/%s_%d.csv", t, a), colClasses = "character", check.names = FALSE, fileEncoding = "UTF-8")
  x <- data.table(classe = x[[1]], gruppo = trimws(x[[2]]), f = nn(x[[3]]), y = nn(x[[grep("^Reddito complessivo - Amm", names(x))]]))
  buchi <<- unique(rbind(buchi, x[is.na(f) | is.na(y), .(gruppo, anno = a0)]))   # celle oscurate dal MEF
  x[is.na(f), f := 0][is.na(y), y := 0]
  x[, `:=`(a = nn(sub("^da (-?[0-9.]+) a .*", "\\1", classe)), b = nn(sub(".* a ", "", classe)))]
  x[grepl("oltre", classe), a := nn(sub("oltre ", "", classe))][grepl("minore|zero", classe) | a < 0, a := -1][]
}
# distribuzione di un gruppo con la SUA forma fine (nessuna ipotesi nazionale)
stima <- function(z, forma = NULL) {
  zeri <- z[a < 0, sum(f)]; z <- z[a >= 0][, k := findInterval(a, tagli)]
  F <- sapply(1:7, function(i) z[k == i, sum(f)]); Y <- sapply(1:7, function(i) z[k == i, sum(y)])
  if (is.null(forma)) { q <- z[k < 7]; m <- q[, pmin(pmax(ifelse(f > 0, y / f, (a + b) / 2), a + 1), b - 1)]; r <- (q$b - m) / (q$b - q$a)
    forma <- data.frame(fascia = rep(q$k, each = 2), lo = c(rbind(q$a, m)), hi = c(rbind(m, q$b)), s = c(rbind(q$f * r, q$f * (1 - r)))); t <- ave(forma$s, forma$fascia, FUN = sum); forma$s <- ifelse(t > 0, forma$s / t, 1 / ave(forma$s, forma$fascia, FUN = length)) }
  d <- distribuzione(zeri, t(F), t(Y), tagli, forma)
  data.table(n = d$n, media = d$media, gini = d$gini, d$Q, quota50 = d$L[, "l50"], quota10 = 1 - d$L[, "l90"], quota1 = 1 - d$L[, "l99"])
}
anni <- as.integer(sub("sesso_(\\d+).csv", "\\1", list.files("dati_grezzi/mef_classi", "^sesso_\\d+.csv$"))); ultimo <- max(anni)
per <- function(t) rbindlist(lapply(Filter(function(a) file.exists(sprintf("dati_grezzi/mef_classi/%s_%d.csv", t, a)), anni), function(a) leggi(t, a)[, stima(.SD), by = gruppo][, anno := a]))
sesso <- per("sesso"); eta <- per("cla_anno")[gruppo != "0 - 14"]
fwrite(rbind(sesso, eta), "dati/redditi_sesso_eta.csv")
print(sesso[, .(gruppo, anno, n, media, p50, gini)]); print(eta[anno == ultimo, .(gruppo, n, media, p50, gini)])
# donne ogni 100 contribuenti, per fascia di reddito (dato diretto)
fasce <- c("zero o meno", "fino a 10 mila", "10-15 mila", "15-26 mila", "26-55 mila", "55-75 mila", "75-120 mila", "oltre 120 mila")
s <- leggi("sesso", ultimo)[, fa := ifelse(a < 0, 1, findInterval(a, tagli) + 1)][, .(f = sum(f)), by = .(fa, gruppo)]
s <- dcast(s, fa ~ gruppo, value.var = "f")[order(fa), .(fascia = fasce[fa], donne = round(100 * Femmine / (Femmine + Maschi), 1))]; print(s)
al <- leggi("sesso", ultimo)[a >= 300000, .(f = sum(f)), by = gruppo]; oltre300 <- al[gruppo == "Femmine", f] / al[, sum(f)] * 100

# Istat: reddito netto mediano delle famiglie per caratteristiche del principale percettore
n <- fread("dati_grezzi/istat/reddito_netto.csv", colClasses = "character"); n <- n[REF_AREA == "IT" & IMPUTED_RENTS == "2" & DATA_TYPE == "REDD_MEDIANO_FAM" & FAM_MAIN_INCOME_SOURCE == "9" &
  NUMBER_HOUSEHOLD_COMP == "99" & HOUSEHOLD_TYPOLOGY == "99" & NUMB_OF_CHILDREN == "9" & NUMB_OF_ELDERLY == "9"]; n <- n[TIME_PERIOD == max(TIME_PERIOD)]
ist <- list(anno = as.integer(n$TIME_PERIOD[1]),
  eta = n[AGE_MAIN_EARNIER != "TOTAL"][match(c("Y_UN35", "Y35-44", "Y45-54", "Y55-64", "Y_GE65"), AGE_MAIN_EARNIER), as.numeric(OBS_VALUE)],
  studio = n[EDU_LEV_MAIN_EARN != "99"][match(c("3", "4", "7", "11"), EDU_LEV_MAIN_EARN), as.numeric(OBS_VALUE)],
  sesso = n[SEX_MAIN_PERCEPTOR != "9"][match(c("1", "2"), SEX_MAIN_PERCEPTOR), as.numeric(OBS_VALUE)]); str(ist)

# BCE: composizione delle attività e medie per lavoro e casa
cb <- fread("dati/bce_composizione.csv"); cb <- cb[trim == max(trim)]; cb[, g := fcase(gruppo == "B50", "B50", gruppo == "D10", "D10", gruppo %in% paste0("D", 6:9), "M40", default = "tutti")]
v <- function(st, vo) sapply(c("B50", "M40", "D10"), function(k) cb[g == k & strumento %in% st & voce == vo, sum(valore)])
att <- v("F_NNA", "A"); comp <- list(casa = v("NUN", "A"), depositi = v("F2M", "A"), aziende = v(c("NUB", "F51M"), "A"), investimenti = v(c("F3", "F511", "F52"), "A"), assicurazioni = v(c("F61", "F62"), "A"), debiti = -v("F_NNA", "L"))
stopifnot(all(abs(Reduce(`+`, comp[1:5]) / att - 1) < .005)); comp <- lapply(comp, function(x) unname(round(100 * x / att, 1))); str(comp)
nw <- fread("dati/bce_patrimonio_netto.csv")[unita == "EUR_R_NH" & trim == max(trim)]; md <- function(k) nw[gruppo == k, valore] * 1000
bce <- list(comp = comp, lavoro = list(autonomi = md("WSS"), pensionati = md("WSR"), dipendenti = md("WSE"), disoccupati = md("WSU")), casa = list(proprietari = md("HSO"), inquilini = md("HST")))

# SHIW: patrimonio mediano per età del capofamiglia (maggior percettore di reddito), euro 2022
rd <- "dati_grezzi/shiw/storico/CSV/"; ch <- c("NQUEST", "ANNO")
co <- fread(paste0(rd, "comp.csv"), select = c(ch, "ETA", "CFRED", "CFDIC")); w <- fread(paste0(rd, "ricf.csv")); setnames(w, toupper(names(w)))
cat("capofamiglia CFRED per anno:\n"); print(co[ANNO >= 1991, .(fam = uniqueN(NQUEST), cf = sum(CFRED == 1, na.rm = TRUE)), by = ANNO])
co <- unique(co[CFRED == 1], by = ch); p <- fread(paste0(rd, "peso.csv")); de <- fread(paste0(rd, "defl.csv"))
d <- merge(merge(w[!is.na(W), c(ch, "W"), with = FALSE], co, by = ch), p, by = ch)[, W := W * de$RIVAL[match(ANNO, de$Anno)]]
d[, eta := cut(ETA, c(0, 34, 44, 54, 64, 200), c("fino a 34", "35-44", "45-54", "55-64", "65 e oltre"))]
qm <- function(x, w) { o <- order(x); x[o][which(cumsum(w[o]) >= sum(w) / 2)[1]] }
sh <- d[!is.na(eta), { b <- replicate(200, { i <- sample.int(.N, .N, TRUE); qm(W[i], PESO[i]) }); .(n = .N, mediana = qm(W, PESO), basso = quantile(b, .05), alto = quantile(b, .95)) }, keyby = .(eta, anno = ANNO)]
fwrite(sh, "dati/shiw_patrimonio_eta.csv"); print(dcast(sh, anno ~ eta, value.var = "mediana")); print(sh[anno == 2022])

arrot <- function(x) lapply(split(x[order(anno)], x[order(anno)]$gruppo), function(z) list(anno = z$anno, n = round(z$n), media = round(z$media), p50 = round(z$p50), p90 = round(z$p90), gini = round(z$gini, 3)))
writeLines(paste0("window.GRUPPI=", toJSON(list(anni = anni, sesso = arrot(sesso), eta = arrot(eta), donne = as.list(s), oltre300 = round(oltre300, 1), istat = ist, bce = bce,
  shiw = lapply(split(sh, sh$eta), function(z) list(anno = z$anno, n = z$n, mediana = round(z$mediana), basso = round(z$basso), alto = round(z$alto)))), auto_unbox = TRUE, digits = NA), ";"), "docs/dati/gruppi.js", useBytes = TRUE)

# ---- verifica indipendente: metodo dei comuni (8 fasce + forma nazionale) contro classi fini vere delle regioni ----
r <- fread("dati/redditi_territori.csv.gz", na.strings = "", encoding = "UTF-8")[livello == "regione"]
nr <- function(x) gsub("[^a-z]", "", tolower(iconv(sub("/.*", "", x), "UTF-8", "ASCII//TRANSLIT")))
vero <- rbindlist(lapply(anni, function(a) { x <- leggi("REG", a); x[grepl("Trent", gruppo), gruppo := "Trentino Alto Adige"]
  x[, .(f = sum(f), y = sum(y)), by = .(gruppo, classe, a, b)][, stima(.SD), by = gruppo][, anno := a] }))
cat("regioni con celle oscurate nella tavola di controllo (escluse):\n"); print(buchi)
k <- merge(vero[!buchi, on = c("gruppo", "anno")][, reg := nr(gruppo)], r[, reg := nr(id)], by = c("reg", "anno"), suffixes = c("_v", "_s")); cat("regioni-anno confrontate:", nrow(k), "di", 20 * length(anni), "\n")
err <- rbindlist(lapply(c("media", "p10", "p25", "p50", "p90", "p95", "p99"), function(i) k[, .(indice = i, reg, anno, errore = 100 * (get(paste0(i, "_s")) / get(paste0(i, "_v")) - 1))]))
err <- rbind(err, rbindlist(lapply(c("gini", "quota50", "quota10", "quota1"), function(i) k[, .(indice = i, reg, anno, errore = 100 * (get(paste0(i, "_s")) - get(paste0(i, "_v"))))])))
cat("percentili: errore in %; Gini e quote: in centesimi / punti percentuali\n"); print(err[, .(medio_assoluto = mean(abs(errore)), massimo = max(abs(errore)), dove = paste(reg, anno)[which.max(abs(errore))]), by = indice])
fwrite(err, "dati/verifica_regioni.csv")
