# Serie pulite per il pezzo sull'1%: quote, medie e soglie (euro 2025), dal 1980.
# Segna gli anni in cui il dato WID è misurato e quelli in cui è stimato/esteso
# (vedi colonne method/source di dati/wid_italia.csv).
# Uso: Rscript script/02_serie.R   (dalla cartella top1_italia)
suppressMessages(library(data.table))
w <- fread("dati/wid_italia.csv")[year >= 1980 & grepl("992j$", variable),
                                   .(variable, percentile, year, value)]
w[, misura := substr(variable, 1, 1)]
w[, concetto := fcase(grepl("ptinc", variable), "reddito_lordo",
                      grepl("diinc", variable), "reddito_disponibile",
                      grepl("hweal", variable), "patrimonio")]
w <- w[!is.na(concetto)]
w[, gruppo := fcase(percentile == "p99p100", "top1",
                    percentile == "p99.9p100", "top01",
                    percentile == "p99.99p100", "top001",
                    percentile == "p90p100", "top10",
                    percentile == "p50p90", "mid40",
                    percentile == "p0p50", "bottom50",
                    percentile == "p0p100", "tutti")]
w[, misura := fcase(misura == "s", "quota", misura == "a", "media_euro2025", misura == "t", "soglia_euro2025")]
# qualità del dato (dai metadati WID)
w[, dato := fcase(
  concetto == "patrimonio" & year %between% c(1995, 2016), "misurato (successioni, Acciari et al.)",
  concetto == "patrimonio", "stimato/esteso",
  concetto == "reddito_lordo" & year %between% c(2004, 2015), "misurato (DINA, Guzzardi et al.)",
  concetto == "reddito_lordo" & year > 2015, "esteso con dati fiscali",
  concetto == "reddito_lordo", "esteso all'indietro (indagine + Alvaredo-Pisano)",
  default = "stimato (redistribuzione WID)")]
out <- dcast(w, concetto + gruppo + year + dato ~ misura, value.var = "value")
out[, quota := round(100 * quota, 2)]
fwrite(out[order(concetto, gruppo, year)], "dati/serie_top1.csv")

# indicatori derivati
top <- dcast(w[misura == "media_euro2025" & gruppo %in% c("top1", "bottom50")], concetto + year ~ gruppo, value.var = "value")
top[, rapporto_top1_bottom50 := round(top1 / bottom50, 1)]
q <- dcast(w[misura == "quota" & gruppo %in% c("top1", "top01")], concetto + year ~ gruppo, value.var = "value")
q[, quota_01_dentro_1 := round(100 * top01 / top1, 1)]
der <- merge(top[, .(concetto, year, rapporto_top1_bottom50)], q[, .(concetto, year, quota_01_dentro_1)], all = TRUE)
fwrite(der, "dati/indicatori_derivati.csv")
cat("Scritti dati/serie_top1.csv e dati/indicatori_derivati.csv\n")
