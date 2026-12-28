# Confini Istat 2025 semplificati per la mappa del sito -> docs/dati/mappa.js (coordinate intere, 1 unità = 400 m)
suppressPackageStartupMessages({library(sf); library(rmapshaper); library(jsonlite)})
b <- "../rischio_comuni/dati_grezzi/istat/confini/2025/"
g <- st_read(list.files(paste0(b, "Com01012025_g"), "shp$", full.names = TRUE), quiet = TRUE)
g <- ms_simplify(g[, c("PRO_COM", "COD_REG", "COD_PROV")], keep = 0.06, keep_shapes = TRUE)
bb <- st_bbox(g); U <- 400
giro <- function(m) { x <- round((m[, 1] - bb["xmin"]) / U, 1); y <- round((bb["ymax"] - m[, 2]) / U, 1)
  k <- c(TRUE, diff(x) != 0 | diff(y) != 0); as.vector(rbind(x[k], y[k])) }
anelli <- function(geo) lapply(Filter(function(m) nrow(m) > 3, do.call(c, lapply(st_cast(st_sfc(geo), "MULTIPOLYGON")[[1]], identity))), giro)
com <- setNames(lapply(st_geometry(g), anelli), g$PRO_COM)
linee <- function(v) { l <- ms_innerlines(aggregate(g[v], list(k = g[[v]]), `[`, 1)); l <- st_cast(st_geometry(l), "LINESTRING"); lapply(l, function(x) giro(unclass(x))) }
dir.create("docs/dati", recursive = TRUE, showWarnings = FALSE)
writeLines(paste0("window.MAPPA=", toJSON(list(w = ceiling((bb["xmax"] - bb["xmin"]) / U)[[1]], h = ceiling((bb["ymax"] - bb["ymin"]) / U)[[1]],
  comuni = com, regioni = linee("COD_REG"), province = linee("COD_PROV")), auto_unbox = TRUE, digits = 1), ";"), "docs/dati/mappa.js")
cat(length(com), "comuni,", round(file.size("docs/dati/mappa.js") / 1e6, 2), "MB\n")
