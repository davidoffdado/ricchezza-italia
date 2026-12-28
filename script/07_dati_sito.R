# Esporta i dati per il sito in docs/dati/ (file .js, così il sito si apre anche con un doppio clic) e i CSV da scaricare.
# Uso: Rscript script/07_dati_sito.R   (dopo 04, 05, 06)
suppressPackageStartupMessages({library(data.table); library(jsonlite)}); source("script/distribuzione.R")
dir.create("docs/dati/serie", recursive = TRUE, showWarnings = FALSE); dir.create("docs/dati/csv", showWarnings = FALSE)
scrivi <- function(nome, x, file) writeLines(paste0(nome, "=", toJSON(x, auto_unbox = TRUE, digits = NA, na = "null"), ";"), file, useBytes = TRUE)
r <- fread("dati/redditi_territori.csv.gz", na.strings = "", encoding = "UTF-8"); ana <- fread("dati/anagrafica_comuni.csv", na.strings = "", encoding = "UTF-8")
ultimo <- max(r$anno); anni <- sort(unique(r$anno))
campi <- c("n", "media", "p50", "gini", "p10", "p90", "p99", "quota50", "quota10", "quota1")
arr <- function(x) { x <- copy(x); for (v in c("n", "media", "p50", "p10", "p90", "p99")) x[, (v) := round(get(v))]
  x[, gini := round(gini, 3)]; for (v in c("quota50", "quota10", "quota1")) x[, (v) := round(100 * get(v), 1)]; x }
s <- arr(r); base <- c("zeri", paste0("F", 1:7), paste0("Y", 1:7))
classi <- function(x) lapply(split(x[, ..base], x$id), function(z) c(round(unlist(z[, 1:8]), 1), round(unlist(z[, 9:15]) / 1000)) |> unname())
serie <- function(x) lapply(split(x, x$id), function(z) unname(lapply(campi, function(k) z[match(anni, anno), get(k)])))

tagli <- c(0, 10000, 15000, 26000, 55000, 75000, 120000)
forma <- forma_nazionale(sprintf("dati_grezzi/mef_classi/classi_%d.csv", ultimo), tagli)
ip <- fromJSON("dati_grezzi/ipca_italia.json"); an_ip <- unlist(ip$dimension$time$category$index)
ipca <- setNames(as.list(unlist(ip$value)[as.character(an_ip)]), names(an_ip))

# Istat: codici territorio -> regioni
cod <- c(ITC1 = "Piemonte", ITC2 = "Valle d'Aosta", ITC3 = "Liguria", ITC4 = "Lombardia", ITDA = "Trentino-Alto Adige", ITD3 = "Veneto", ITD4 = "Friuli-Venezia Giulia",
  ITD5 = "Emilia-Romagna", ITE1 = "Toscana", ITE2 = "Umbria", ITE3 = "Marche", ITE4 = "Lazio", ITF1 = "Abruzzo", ITF2 = "Molise", ITF3 = "Campania", ITF4 = "Puglia",
  ITF5 = "Basilicata", ITF6 = "Calabria", ITG1 = "Sicilia", ITG2 = "Sardegna", IT = "Italia")
g <- fread("dati_grezzi/istat/gini_regioni.csv")[IMPUTED_RENTS == 2 & REF_AREA %in% names(cod), .(luogo = cod[REF_AREA], anno = TIME_PERIOD, gini = OBS_VALUE)]
n <- fread("dati_grezzi/istat/reddito_netto.csv", colClasses = "character")
ist <- n[IMPUTED_RENTS == "2" & FAM_MAIN_INCOME_SOURCE == "9" & NUMBER_HOUSEHOLD_COMP == "99" & HOUSEHOLD_TYPOLOGY == "99" & NUMB_OF_CHILDREN == "9" & NUMB_OF_ELDERLY == "9" &
  SEX_MAIN_PERCEPTOR == "9" & AGE_MAIN_EARNIER == "TOTAL" & EDU_LEV_MAIN_EARN == "99" & LABPROF_STATUS_C_MAIN_EARNER == "99" & REF_AREA %in% names(cod),
  .(luogo = cod[REF_AREA], anno = as.integer(TIME_PERIOD), tipo = fifelse(grepl("MEDIANO", DATA_TYPE), "mediana", "media"), v = as.numeric(OBS_VALUE))]
cat("Istat: ultimo anno Gini", max(g$anno), "reddito", max(ist$anno), "luoghi", uniqueN(ist$luogo), "\n")
stopifnot(!anyDuplicated(ist, by = c("luogo", "anno", "tipo")), !anyDuplicated(g, by = c("luogo", "anno")))
istat <- merge(g, dcast(ist, luogo + anno ~ tipo, value.var = "v"), by = c("luogo", "anno"), all = TRUE)
fwrite(istat, "dati/istat_regioni.csv")

# BCE
b <- fread("dati/bce_patrimonio_netto.csv"); bu <- function(gr, un) b[gruppo == gr & unita == un][order(trim), .(trim, valore)]
tr <- sort(unique(b[unita == "GI", trim])); val <- function(gr, un) bu(gr, un)[match(tr, trim), valore]
ut <- max(tr); q <- function(gr, un) b[gruppo == gr & unita == un & trim == ut, valore]
tot <- q("_Z", "EUR"); d10 <- sapply(c("Q1", "Q2", "B50", "D6", "D7", "D8", "D9", "D10"), q, un = "EUR") / tot * 100
comp <- fread("dati/bce_composizione.csv")[trim == ut]
bce <- list(trim = tr, gini = val("_Z", "GI"), media = val("_Z", "EUR_MN"), mediana = val("_Z", "EUR_MD"), top10 = val("T10", "PT"), top5 = val("T5", "PT"), b50 = val("B50", "PT"),
  decimi = unname(round(c(rep(d10["Q1"] / 2, 2), rep(d10["Q2"] / 2, 2), d10["B50"] - d10["Q1"] - d10["Q2"], d10[4:8]), 2)),
  soglie = list(p20 = q("Q2", "EUR_T"), p40 = q("Q3", "EUR_T"), p50 = NULL, p60 = q("Q4", "EUR_T"), D6 = q("D6", "EUR_T"), D7 = q("D7", "EUR_T"), D8 = q("D8", "EUR_T"), D9 = q("D9", "EUR_T"), D10 = q("D10", "EUR_T")),
  medie = list(B50 = q("B50", "EUR_R_NH") * 1000, D10 = q("D10", "EUR_R_NH") * 1000),
  comp = lapply(split(comp, comp$gruppo), function(z) setNames(as.list(z$valore), paste0(z$strumento, z$voce))))
# WID
w <- fread("dati/serie_top1.csv"); wq <- function(co, gr, da, a) w[concetto == co & gruppo == gr & year %between% c(da, a)][order(year), .(year, quota, soglia = round(soglia_euro2025), media = round(media_euro2025))]
wid <- list(reddito = lapply(c(b50 = "bottom50", top10 = "top10", top1 = "top1", top01 = "top01"), function(x) as.list(wq("reddito_lordo", x, 1980, 2025))),
  patrimonio = lapply(c(b50 = "bottom50", top10 = "top10", top1 = "top1", top01 = "top01"), function(x) as.list(wq("patrimonio", x, 1995, 2016))))
# SHIW: sotto 200 famiglie non si pubblica
sr <- fread("dati/shiw_patrimonio_regioni.csv")[n >= 200]; sa <- fread("dati/shiw_patrimonio_aree.csv")
sh <- function(z) lapply(split(z, z$indice), function(k) list(v = signif(k$valore[1], 4), b = signif(k$basso[1], 4), a = signif(k$alto[1], 4)))
shiw <- list(regioni = lapply(split(sr, sr$luogo), function(z) c(list(n = z$n[1]), sh(z))),
  aree = lapply(split(sa, sa$luogo), function(z) { z <- z[order(anno)]; c(list(anno = unique(z$anno)), lapply(split(z, z$indice), function(k) round(k$valore, 4))) }))

el <- as.data.table(readxl::read_excel("dati/Elenco-comuni-italiani.xlsx", .name_repair = "minimal")); el <- el[, .SD, .SDcols = !duplicated(names(el))]
el <- unique(el[, .(s = get(grep("Sigla", names(el), value = TRUE)[1]), p = get(grep("Denominazione dell", names(el), value = TRUE)[1]))])
el[is.na(s), s := "NA"]   # la sigla di Napoli viene letta come valore mancante
# il MEF usa ancora le province sarde in vigore fino al 2025
r_nome <- c(setNames(el$p, el$s), SU = "Sud Sardegna"); stopifnot(all(unique(ana$sigla) %in% names(r_nome)))
rgn <- unique(ana[, .(sigla, prov, regione, area)])
scrivi("window.ITALIA", list(anno = ultimo, anni = anni, campi = campi, tagli = tagli, forma = as.list(forma), ipca = ipca,
  classi = c(classi(r[livello == "italia" & anno == ultimo]), classi(r[livello == "regione" & anno == ultimo]), classi(r[livello == "provincia" & anno == ultimo])),
  serie = c(serie(s[livello == "italia"]), serie(s[livello == "area"]), serie(s[livello == "regione"]), serie(s[livello == "provincia"])),
  province = lapply(split(rgn, rgn$sigla), function(z) list(nome = r_nome[z$sigla[1]] |> unname(), regione = z$regione[1], area = z$area[1])),
  istat = as.list(istat), bce = bce, wid = wid, shiw = shiw), "docs/dati/italia.js")
u <- merge(s[livello == "comune" & anno == ultimo][, pro_com := as.integer(id)], ana[, .(pro_com, nome, sigla)], by = "pro_com")[order(-n)]
x <- r[livello == "comune" & anno == ultimo]; x <- x[match(u$id, id)]
righe <- lapply(seq_len(nrow(u)), function(i) list(u$pro_com[i], u$nome[i], u$sigla[i], unname(unlist(u[i, ..campi])), unname(c(round(unlist(x[i, ..base][, 1:8]), 1), round(unlist(x[i, ..base][, 9:15]) / 1000)))))
scrivi("window.COMUNI", righe, "docs/dati/comuni.js")
sc <- merge(s[livello == "comune"][, pro_com := as.integer(id)], ana[, .(pro_com, sigla)], by = "pro_com")
for (p in unique(sc$sigla)) scrivi(sprintf("(window.SERIE=window.SERIE||{})[%s]", toJSON(p, auto_unbox = TRUE)), serie(sc[sigla == p]), sprintf("docs/dati/serie/%s.js", p))

# CSV da scaricare
pub <- function(z) z[, .(anno, contribuenti = n, reddito_medio = media, reddito_mediano = p50, gini, p10, p90, p99, quota_50_piu_povero = quota50, quota_10_piu_ricco = quota10, quota_1_piu_ricco = quota1)]
cc <- merge(s[livello == "comune"][, pro_com := as.integer(id)], ana[, .(pro_com, comune = nome, provincia = sigla, regione)], by = "pro_com")[order(pro_com, anno)]
for (a in ultimo) fwrite(cbind(cc[anno == a, .(pro_com, comune, provincia, regione)], pub(cc[anno == a])), sprintf("docs/dati/csv/redditi_comuni_%d.csv", a), bom = TRUE)
fwrite(cbind(cc[, .(pro_com, comune, provincia, regione)], pub(cc)), "docs/dati/csv/redditi_comuni_2000_oggi.csv.gz")
z <- s[livello != "comune"]; fwrite(cbind(z[, .(livello, territorio = id)], pub(z)), "docs/dati/csv/redditi_italia_regioni_province.csv", bom = TRUE)
fwrite(sr, "docs/dati/csv/shiw_patrimonio_regioni.csv"); fwrite(sa, "docs/dati/csv/shiw_patrimonio_aree.csv")
file.copy(c("dati/bce_patrimonio_netto.csv", "dati/istat_regioni.csv"), "docs/dati/csv/", overwrite = TRUE)
f <- list.files("docs/dati", recursive = TRUE, full.names = TRUE); cat(length(f), "file,", round(sum(file.size(f)) / 1e6, 1), "MB\n"); print(file.size("docs/dati/comuni.js", "docs/dati/italia.js"))
