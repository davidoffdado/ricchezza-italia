# Redditi Irpef 2000-ultimo anno per comune, provincia, regione, area e Italia:
# media, mediana, percentili, Gini, quote dei gruppi. Comuni ai confini 2025.
# Uso: Rscript script/04_redditi_territori.R
suppressPackageStartupMessages(library(data.table)); setDTthreads(2)
source("script/distribuzione.R")
tagli <- c(0, 10000, 15000, 26000, 55000, 75000, 120000)
anni <- sort(as.integer(sub("\\.zip", "", list.files("dati_grezzi/mef_comuni", "^\\d{4}\\.zip$"))))
num <- function(v) suppressWarnings(as.numeric(v))

leggi <- function(a) {
  dir <- file.path(tempdir(), a); dir.create(dir, showWarnings = FALSE)
  f <- unzip(sprintf("dati_grezzi/mef_comuni/%d.zip", a), exdir = dir)[1]
  # fill e quote disattivati: nomi con apostrofi e ultimo campo vuoto
  x <- suppressWarnings(fread(f, sep = ";", encoding = "UTF-8", colClasses = "character", fill = TRUE, quote = "", na.strings = NULL))
  n <- names(x)
  fr <- grep("^Reddito complessivo (minore|da|oltre).*Frequenza", n, value = TRUE)
  am <- grep("^Reddito complessivo (minore|da|oltre).*Ammontare", n, value = TRUE)
  stopifnot(length(fr) == 8, length(am) == 8)
  d <- data.table(anno = a, cat = x[["Codice catastale"]], istat = as.integer(x[[grep("^Codice Istat", n)[1]]]),
                  nome = x[["Denominazione Comune"]], sigla = x[["Sigla Provincia"]], regione = x[["Regione"]],
                  contribuenti = num(x[["Numero contribuenti"]]))
  for (k in 1:8) { d[, paste0("f", k - 1) := num(x[[fr[k]]])]; d[, paste0("y", k - 1) := num(x[[am[k]]])] }
  tf <- grep("^Reddito complessivo - Freq", n, value = TRUE); ta <- grep("^Reddito complessivo - Amm", n, value = TRUE)
  d[, tot_f := if (length(tf)) num(x[[tf]]) else NA_real_]
  d[, tot_y := if (length(ta)) num(x[[ta]]) else NA_real_]
  d[!is.na(contribuenti)]
}
d <- rbindlist(lapply(anni, leggi))

# ---- celle oscurate ----
# Fino al 2022 il MEF nasconde solo i gruppi fino a 3 persone: si mettono 2 persone con la media nazionale della fascia.
# Dal 2023 nasconde anche altre celle (per non farle ricavare per differenza), ma pubblica i totali del comune:
# le persone e i redditi mancanti si ripartiscono fra le fasce vuote in modo da tornare ai totali.
K <- 1:7
mn <- d[, lapply(K, function(k) sum(get(paste0("y", k)), na.rm = TRUE) / sum(get(paste0("f", k)), na.rm = TRUE)), by = anno]
fn <- d[, lapply(K, function(k) sum(get(paste0("f", k)), na.rm = TRUE)), by = anno]
F <- as.matrix(d[, paste0("f", K), with = FALSE]); Y <- as.matrix(d[, paste0("y", K), with = FALSE])
nM <- as.matrix(mn[match(d$anno, anno), -1]); nF <- as.matrix(fn[match(d$anno, anno), -1]); vuote <- is.na(F)
f0 <- fcoalesce(d$f0, 0)
F[vuote & is.na(d$tot_f)] <- 2
Y[vuote & is.na(d$tot_f)] <- (F * nM)[vuote & is.na(d$tot_f)]
for (i in which(!is.na(d$tot_f) & (rowSums(vuote) > 0))) {
  v <- vuote[i, ]; R <- max(d$tot_f[i] - f0[i] - sum(F[i, !v]), 0); A <- max(d$tot_y[i] - sum(Y[i, !v], na.rm = TRUE), 0)
  if (R == 0) { F[i, v] <- 0; Y[i, v] <- 0; next }
  m <- nM[i, v]; s <- nF[i, v] / sum(nF[i, v]); mt <- A / R
  if (sum(v) > 1) {       # pesi inclinati: persone per fascia compatibili con il reddito medio mancante
    x <- log(m); g <- function(l) { w <- s * exp(l * (x - mean(x))); w / sum(w) }
    h <- function(l) sum(g(l) * m) - mt
    if (mt > min(m) * 1.001 && mt < max(m) * .999) s <- g(uniroot(h, c(-60, 60))$root) else s <- as.numeric(m == (if (mt <= min(m)) min(m) else max(m)))
  }
  F[i, v] <- R * s; y <- F[i, v] * m; Y[i, v] <- y * A / sum(y)
}
v <- is.na(Y); Y[v] <- F[v] * nM[v]
zeri <- pmax(d$contribuenti - rowSums(F), 0)     # reddito nullo o negativo: tutti a zero
d[, (paste0("F", K)) := as.data.table(F)]; d[, (paste0("Y", K)) := as.data.table(Y)]; d[, zeri := zeri]

# ---- confini 2025 ----
ult <- d[anno == max(anno) & istat > 0, .(cat, pro_com = istat, comune = nome, sigla)]
d[, pro_com := ult$pro_com[match(cat, ult$cat)]]
r <- fread("dati/raccordo_comuni_2026.csv", encoding = "UTF-8")
r <- r[order(-quota)][!duplicated(paste(anno, pro_com))]
r25 <- r[anno == 2025, .(pro_com_2026, pc25 = pro_com)]
for (a in c(2011, 2021, 2023, 2024)) {
  rr <- merge(r[anno == a, .(pro_com, comune = toupper(comune), pro_com_2026)], r25, by = "pro_com_2026")
  i <- d[, which(is.na(pro_com) & istat > 0)]
  d[i, pro_com := rr$pc25[match(istat, rr$pro_com)]]
  i <- d[, which(is.na(pro_com) & istat > 0)]
  d[i, pro_com := rr$pc25[match(nome, rr$comune)]]
}
# fusioni precedenti al 2011, non coperte dal raccordo (codici catastali)
a_mano <- c(A839 = "LEDRO", C944 = "LEDRO", F286 = "LEDRO", G644 = "LEDRO", L162 = "LEDRO", L163 = "LEDRO", A901 = "COMANO TERME", E658 = "COMANO TERME",
  B545 = "CAMPOLONGO TAPOGLIANO", L044 = "CAMPOLONGO TAPOGLIANO", C965 = "GRAVEDONA ED UNITI", D986 = "GRAVEDONA ED UNITI", E151 = "GRAVEDONA ED UNITI",
  E667 = "LONATO DEL GARDA", I167 = "SAN SIRO", I252 = "SAN SIRO")
stopifnot(all(a_mano %in% ult$comune))
d[is.na(pro_com) & cat %in% names(a_mano), pro_com := ult$pro_com[match(a_mano[cat], ult$comune)]]
senza <- unique(d[is.na(pro_com) & istat > 0, .(cat, nome, sigla)])
if (nrow(senza)) { cat("Comuni soppressi non ricollocati (restano solo nel totale Italia):", nrow(senza), "\n"); print(senza) }

# ---- anagrafica ----
u <- d[anno == max(anno) & istat > 0]
ist <- as.data.table(readxl::read_excel("dati/Elenco-comuni-italiani.xlsx", .name_repair = "minimal"))
nn <- names(ist); ist <- ist[, .SD, .SDcols = !duplicated(nn)]
g <- function(p) grep(p, names(ist), value = TRUE)[1]
an <- ist[, .(cat = get(g("Catastale")), nome = get(g("Denominazione in italiano")), prov = get(g("sovracomunale \\(valida|Unità territoriale sovracomunale")),
              regione = get(g("Denominazione Regione")), area = get(g("Ripartizione geografica$")))]
cat("colonne usate:", g("sovracomunale \\(valida|Unità territoriale sovracomunale"), "|", g("Ripartizione geografica$"), "\n")
ana <- merge(ult, an, by = "cat", all.x = TRUE)
nonna <- ana[!is.na(regione)][!duplicated(sigla)]
i <- which(is.na(ana$regione)); j <- match(ana$sigla[i], nonna$sigla)
ana[i, `:=`(prov = nonna$prov[j], regione = nonna$regione[j], area = nonna$area[j])]
ana[is.na(nome), nome := gsub("(^|[ '-])([a-z])", "\\1\\U\\2", tolower(comune), perl = TRUE)]
cat("comuni:", nrow(ana), "senza regione:", ana[is.na(regione), .N], "\n")
fwrite(ana, "dati/anagrafica_comuni.csv")

# ---- calcolo ----
somma <- c("zeri", paste0("F", K), paste0("Y", K))
d <- merge(d, ana[, .(pro_com, nm = comune, sg = sigla, prov, rg = regione, area)], by = "pro_com", all.x = TRUE)
forme <- sapply(as.character(2012:max(anni)), function(a) forma_nazionale(sprintf("dati_grezzi/mef_classi/classi_%s.csv", a), tagli), simplify = FALSE)
livelli <- list(comune = "pro_com", provincia = "sg", regione = "rg", area = "area", italia = NULL)
ris <- rbindlist(lapply(names(livelli), function(l) {
  x <- if (l == "italia") d[, lapply(.SD, sum), by = anno, .SDcols = somma][, id := "IT"]
       else d[!is.na(pro_com), lapply(.SD, sum), by = c("anno", livelli[[l]]), .SDcols = somma]
  if (l != "italia") setnames(x, livelli[[l]], "id")
  # forma nazionale dell'anno; prima del 2012 le classi fini non ci sono e si usa quella del 2012
  rbindlist(lapply(split(x, x$anno), function(x) {
  q <- distribuzione(x$zeri, x[, paste0("F", K), with = FALSE], x[, paste0("Y", K), with = FALSE], tagli, forme[[as.character(max(x$anno[1], 2012))]])
  cbind(livello = l, id = as.character(x$id), anno = x$anno, x[, ..somma], n = q$n, media = q$media, gini = q$gini, q$Q, q$L) }))
}))
ris[, `:=`(quota50 = l50, quota10 = 1 - l90, quota1 = 1 - l99)]
# sotto queste soglie le stime non hanno senso: non si pubblicano
ris[n < 300, c("gini", "p10", "p25", "p75", "p90", "p95", "quota50", "quota10") := NA]
ris[n < 2000, c("p99", "quota1") := NA]
fwrite(ris, "dati/redditi_territori.csv.gz")

# ---- controllo: 8 classi contro ventili ufficiali e classi fini ----
cat("\nITALIA\n"); print(ris[livello == "italia", .(anno, n, media = round(media), p50 = round(p50), p90 = round(p90), p95 = round(p95), p99 = round(p99),
  gini = round(gini, 4), quota50 = round(100 * quota50, 2), quota10 = round(100 * quota10, 2), quota1 = round(100 * quota1, 2))])
s <- fread("dati/controllo_ventili.csv")
cat("\nVENTILI E CLASSI FINI (progetto irpef_concentrazione)\n")
print(s[, .(anno, contribuenti, media = round(1e6 * reddito_mld * 1e3 / contribuenti), mediana, p90, p95, soglia1 = round(soglia1), gini_lordo, redd_meta_bassa, redd_top10, redd_top1)])
# prova: quanto si sbaglia usando la forma di un anno lontano (2012 per il 2024)? È il caso degli anni 2000-2011
x <- d[anno == max(anno), lapply(.SD, sum), .SDcols = somma]
q <- distribuzione(x$zeri, x[, paste0("F", K), with = FALSE], x[, paste0("Y", K), with = FALSE], tagli, forme[["2012"]])
cat("\nultimo anno con la forma del 2012:\n"); print(round(c(q$gini, q$Q, q$L), 4))
print(ris[livello == "regione" & anno == max(anno), .(id, n, media, p50, gini, quota1)][order(-media)])
