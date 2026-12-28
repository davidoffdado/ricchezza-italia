# Povertà assoluta e relativa (Istat) e rischio di povertà (Eurostat) -> docs/dati/poverta.js
suppressPackageStartupMessages({library(data.table); library(jsonlite)})
p <- fread("dati_grezzi/istat/poverta.csv", colClasses = "character")[, .(luogo = REF_AREA, tipo = DATA_TYPE, linea = POVERTY_LINES, comp = NUMBER_HOUSEHOLD_COMP, fam = HOUSEHOLD_TYPOLOGY,
  etaf = AGE_REFERENCE_PERSON, studio = EDU_LEV_REFPERS, lav = LABPROF_STATUS_B_REF, sesso = SEX, eta = AGE, anno = as.integer(TIME_PERIOD), v = as.numeric(OBS_VALUE))]
u <- max(p$anno); base <- p[comp == "TOT" & fam == "HH" & etaf == "TOTAL" & studio == "99" & lav == "ALL" & sesso == "9"]
uno <- function(t, ...) base[tipo == t & luogo == "IT" & eta == "TOTAL" & linea == "ALL"][order(anno)]
serie <- function(t, l = "IT", e = "TOTAL") { z <- base[tipo == t & luogo == l & eta == e & linea == "ALL"][order(anno)]; stopifnot(!anyDuplicated(z$anno)); list(anno = z$anno, v = z$v) }
fam <- function(col, cod) { z <- p[tipo == "INCID_POVASS_FAM" & luogo == "IT" & anno == u]; for (k in setdiff(c("comp", "fam", "etaf", "studio", "lav"), col)) z <- z[get(k) == c(comp = "TOT", fam = "HH", etaf = "TOTAL", studio = "99", lav = "ALL")[[k]]]
  r <- z[match(cod, get(col)), v]; stopifnot(!anyNA(r)); setNames(as.list(r), names(cod)) }
reg <- c(ITC1 = "Piemonte", ITC2 = "Valle d'Aosta", ITC3 = "Liguria", ITC4 = "Lombardia", ITDA = "Trentino-Alto Adige", ITD3 = "Veneto", ITD4 = "Friuli-Venezia Giulia", ITD5 = "Emilia-Romagna",
  ITE1 = "Toscana", ITE2 = "Umbria", ITE3 = "Marche", ITE4 = "Lazio", ITF1 = "Abruzzo", ITF2 = "Molise", ITF3 = "Campania", ITF4 = "Puglia", ITF5 = "Basilicata", ITF6 = "Calabria", ITG1 = "Sicilia", ITG2 = "Sardegna")
rel <- base[tipo == "INCID_POVREL_INDIV" & eta == "TOTAL" & anno == u & luogo %in% names(reg), .(regione = reg[luogo], relativa = v)]
# Eurostat: codici Nuts 2021 (ITH, ITI); Trento e Bolzano separati
e <- fromJSON("dati_grezzi/istat/eurostat_rischio_poverta.json"); gi <- unlist(e$dimension$geo$category$index); ti <- unlist(e$dimension$time$category$index); stopifnot(prod(e$size) == length(gi) * length(ti))
ev <- unlist(e$value); val <- function(g, t) unname(ev[as.character(gi[[g]] * length(ti) + ti[[t]])])
ut <- names(which.max(ti[sapply(names(ti), function(t) !is.na(val("IT", t)))]))
conv <- sub("ITHA", NA, sub("ITE", "ITI", sub("ITD", "ITH", names(reg)))); names(conv) <- reg
rel[, rischio := sapply(regione, function(r) if (is.na(conv[[r]])) NA_real_ else val(conv[[r]], ut))]
rel <- rel[order(-relativa)]; print(rel); fwrite(rel, "dati/poverta_regioni.csv")
so <- p[tipo == "SOGLIA_POVREL" & anno == u & luogo == "IT"]; so <- so[match(c("N1", "N2", "N3", "N4", "N5"), comp), v]
out <- list(anno = u, famiglie = ult <- base[tipo == "FAM_POVASS_VAL" & luogo == "IT" & eta == "TOTAL" & anno == u, v], persone = base[tipo == "INDIV_POVASS_VAL" & luogo == "IT" & eta == "TOTAL" & anno == u, v],
  ass_fam = serie("INCID_POVASS_FAM"), ass_ind = serie("INCID_POVASS_INDIV"), minori = serie("INCID_POVASS_INDIV", e = "Y_UN17"), anziani = serie("INCID_POVASS_INDIV", e = "Y_GE65"),
  rel_ind = serie("INCID_POVREL_INDIV"), intensita = serie("INTENS_POVASS_FAM"), aree = lapply(c("Nord-ovest" = "ITC", "Nord-est" = "ITD", Centro = "ITE", Sud = "ITF", Isole = "ITG"), function(l) serie("INCID_POVASS_INDIV", l)),
  eta = setNames(as.list(base[tipo == "INCID_POVASS_INDIV" & luogo == "IT" & anno == u][match(c("Y_UN17", "Y18-34", "Y35-64", "Y_GE65"), eta), v]), c("fino a 17 anni", "18-34 anni", "35-64 anni", "65 anni e oltre")),
  cittadinanza = fam("fam", c("tutti italiani" = "WH_FR_HH", "italiani e stranieri" = "NAT_FR_HH", "tutti stranieri" = "ALL_NNAT")),
  figli = fam("fam", c("un figlio minore" = "1MINCH", "due figli minori" = "2MINCH", "tre o più figli minori" = "3MINCH", "genitore solo" = "SNGP")),
  lavoro = fam("lav", c("dirigente, quadro o impiegato" = "EXMMGWC", "pensionato" = "RET", "operaio" = "WRK", "in cerca di lavoro" = "SEEKJ")),
  studio = fam("studio", c("elementare o nessun titolo" = "3", "licenza media" = "4", "diploma o laurea" = "8")),
  soglia = so, regioni = as.list(rel), rischio_it = val("IT", ut), anno_rischio = as.integer(ut)); str(out, max.level = 2)
writeLines(paste0("window.POVERTA=", toJSON(out, auto_unbox = TRUE, digits = NA, na = "null"), ";"), "docs/dati/poverta.js", useBytes = TRUE)
