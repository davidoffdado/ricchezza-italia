# Scarica tutte le fonti del portale in dati_grezzi/ (cartella esclusa da git).
# Uso, dalla cartella reddito_italia:
#   Rscript script/03_scarica_fonti.R            scarica solo quello che manca
#   Rscript script/03_scarica_fonti.R aggiorna   riscarica BCE, Istat e prezzi (cambiano durante l'anno)
options(timeout = 600)
aggiorna <- "aggiorna" %in% commandArgs(TRUE)
for (d in c("mef_comuni", "mef_classi", "shiw", "dwa", "istat"))
  dir.create(file.path("dati_grezzi", d), recursive = TRUE, showWarnings = FALSE)
prendi <- function(url, file, rifai = FALSE, ...) {
  if (file.exists(file) && !rifai) return(invisible())
  tmp <- paste0(file, ".tmp")
  ok <- tryCatch({ download.file(url, tmp, mode = "wb", quiet = TRUE, ...); file.size(tmp) > 1000 },
                 error = function(e) FALSE, warning = function(w) FALSE)
  if (ok) { unlink(file); file.rename(tmp, file) } else unlink(tmp)
  cat(if (ok) "ok     " else "FALLITO", file, "\n")
}
ultimo <- as.integer(format(Sys.Date(), "%Y")) - 1   # ultimo anno d'imposta che potrebbe essere uscito

# 1. MEF, redditi Irpef per comune (anno d'imposta)
for (a in 2000:ultimo) prendi(sprintf(
  "https://www1.finanze.gov.it/finanze/analisi_stat/public/v_4_0_0/contenuti/Redditi_e_principali_variabili_IRPEF_su_base_comunale_CSV_%d.zip", a),
  sprintf("dati_grezzi/mef_comuni/%d.zip", a))
# 2. MEF, Italia per classi di reddito fini e per ventili (anno di dichiarazione = anno d'imposta + 1)
for (a in 2012:ultimo) for (t in c(classi = "02", ventili = "03")) prendi(sprintf(
  "https://www1.finanze.gov.it/finanze/analisi_stat/public/index.php?tree=%dAAPFTOT02%s%s&page=1&media=media&personalizza=no&export=3",
  a + 1, "06", t), sprintf("dati_grezzi/mef_classi/%s_%d.csv", if (t == "02") "classi" else "ventili", a))
# 3. BCE, conti distributivi della ricchezza (trimestrali)
prendi("https://data-api.ecb.europa.eu/service/data/DWA/Q.IT.S14......S.N?format=csvdata&detail=dataonly",
       "dati_grezzi/dwa/dwa_italia.csv", aggiorna)
# 4. Istat, reddito netto familiare e Gini per regione (indagine Eu-Silc)
sdmx <- c(Accept = "application/vnd.sdmx.data+csv;version=1.0.0")
prendi("https://esploradati.istat.it/SDMXWS/rest/data/IT1,32_221_DF_DCCV_GINIREDD_1,1.0/ALL?",
       "dati_grezzi/istat/gini_regioni.csv", aggiorna, headers = sdmx)
prendi("https://esploradati.istat.it/SDMXWS/rest/data/IT1,32_292,1.0/ALL?",
       "dati_grezzi/istat/reddito_netto.csv", aggiorna, headers = sdmx)
# 5. Eurostat, prezzi al consumo (Ipca)
prendi("https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/prc_hicp_aind?geo=IT&coicop=CP00&unit=INX_A_AVG",
       "dati_grezzi/ipca_italia.json", aggiorna)
# 6. Banca d'Italia, archivio storico dell'indagine sui bilanci delle famiglie (microdati: non ripubblicare)
prendi("https://www.bancaditalia.it/statistiche/tematiche/indagini-famiglie-imprese/bilanci-famiglie/distribuzione-microdati/documenti/storico/storico_ascii.zip",
       "dati_grezzi/shiw/storico_ascii.zip")
if (file.exists("dati_grezzi/shiw/storico_ascii.zip") && !dir.exists("dati_grezzi/shiw/storico"))
  unzip("dati_grezzi/shiw/storico_ascii.zip", exdir = "dati_grezzi/shiw/storico")
# 7. MEF, classi di reddito fini per sesso, età e regione (anno d'imposta = anno del file - 1; dal 2016)
for (a in 2016:ultimo) for (t in c("sesso", "cla_anno", "REG")) prendi(sprintf(
  "https://www1.finanze.gov.it/finanze/analisi_stat/public/v_4_0_0/contenuti/%s_calcolo_irpef_%d.csv", t, a + 1),
  sprintf("dati_grezzi/mef_classi/%s_%d.csv", t, a))
# 8. Povertà: Istat (assoluta e relativa, dalla spesa) ed Eurostat (rischio di povertà, dal reddito)
prendi("https://esploradati.istat.it/SDMXWS/rest/data/IT1,34_727,1.0/ALL?", "dati_grezzi/istat/poverta.csv", aggiorna, headers = sdmx)
nuts <- c("IT", "ITC1", "ITC2", "ITC3", "ITC4", "ITH1", "ITH2", "ITH3", "ITH4", "ITH5", "ITI1", "ITI2", "ITI3", "ITI4", "ITF1", "ITF2", "ITF3", "ITF4", "ITF5", "ITF6", "ITG1", "ITG2")
prendi(paste0("https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/ilc_li41?", paste0("geo=", nuts, collapse = "&")), "dati_grezzi/istat/eurostat_rischio_poverta.json", aggiorna)
