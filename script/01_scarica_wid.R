# Scarica da WID.world le serie sull'Italia per il pezzo sull'1% più ricco.
# Quote (s), soglie (t) e medie (a) per reddito prima delle imposte (ptinc),
# reddito disponibile (diinc), reddito fiscale (fiinc) e patrimonio netto (hweal).
# Le medie e le soglie WID sono già in valuta locale a prezzi costanti dell'ultimo anno.
# Uso: Rscript script/01_scarica_wid.R   (dalla cartella top1_italia)

library(wid)
library(data.table)

dir.create("dati", showWarnings = FALSE)

percentili <- c("p0p50", "p50p90", "p90p100", "p99p100", "p99.9p100", "p99.99p100", "p0p100")

concetti <- c("ptinc", "diinc", "fiinc", "hweal")
indicatori <- c(
  paste0("s", concetti),   # quote
  paste0("t", concetti),   # soglie
  paste0("a", concetti)    # medie
)

scarica <- function(ind) {
  message("Scarico ", ind)
  out <- tryCatch(
    download_wid(indicators = ind, areas = "IT", perc = percentili,
                 years = "all", metadata = TRUE),
    error = function(e) { message("  errore: ", conditionMessage(e)); NULL }
  )
  if (is.null(out) || nrow(out) == 0) return(NULL)
  as.data.table(out)
}

wid <- rbindlist(lapply(indicatori, scarica), fill = TRUE)

# tieni solo le colonne utili (i metadati restano per citare le fonti)
fwrite(wid, "dati/wid_italia.csv")

riepilogo <- wid[, .(anni = paste(min(year), max(year), sep = "-"), n = .N),
                 by = .(variable, percentile)][order(variable, percentile)]
fwrite(riepilogo, "dati/wid_italia_riepilogo.csv")
print(riepilogo, nrows = 500)
