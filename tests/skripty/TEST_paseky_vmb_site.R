# Spustit z korene repozitare: Rscript tests/skripty/TEST_paseky_vmb_site.R
base::source("R/00_config/make_wkt_site.R")
base::source("R/01_stanoviste/paseky/paseky_load_site.R")
for (script in base::c("spat", "sum", "batch")) {
  base::source(base::sprintf("R/01_stanoviste/functions/FUN_paseky_%s.R", script))
}
base::source("R/01_stanoviste/functions/FUN_stanoviste_paseky.R")

# Dve oddelene casti A obsahuji dva okrsky s odlisnou historii aktualizace.
geometry <- sf::st_as_sfc(base::c(
  "POLYGON ((0 0, 100 0, 100 100, 0 100, 0 0))",
  "POLYGON ((200 0, 300 0, 300 100, 200 100, 200 0))",
  "POLYGON ((2000 0, 2100 0, 2100 100, 2000 100, 2000 0))"
), crs = 5514)
site <- sf::st_sf(SITECODE = base::c("A", "A", "B"), geometry = geometry)
segments <- sf::st_sf(
  HABITAT = "9110", BIOTOP = "L5.1", STEJ_PR = 100, SEGMENT_ID = 1:2,
  REGION_ID = base::c("R1", "R2"), geometry = geometry[1:2]
)
calls <- base::integer()
read_fixture <- function(vmb_x, wkt_filter) {
  calls <<- base::c(calls, vmb_x)
  bbox <- sf::st_bbox(sf::st_as_sfc(wkt_filter, crs = 5514))
  base::stopifnot(base::all(base::as.numeric(bbox) == base::c(-500, -500, 800, 600)))
  layer <- segments
  if (vmb_x == 1) {
    layer$DATUM <- base::as.Date("2004-01-01")
    return(base::list(vmb_shp_sjtsk_orig = layer))
  }
  layer$DATUM <- base::as.Date("2014-01-01")
  layer$ROK_AKT <- 2014L
  if (vmb_x == 2) {
    return(base::list(vmb_shp_sjtsk_a1 = layer, vmb_pb_x_a1 = layer))
  }
  layer$DATUM[2] <- base::as.Date("2024-01-01")
  base::list(vmb_pb_x_akt = layer)
}

inputs <- base::list(site = site, repo_root = base::getwd(),
                     make_wkt_site = make_wkt_site, load_vmb = read_fixture)
targets <- tibble::tibble(SITECODE = base::c("A", "B", "A"),
                          HABITAT_CODE = base::c("9110", "6510", "L5.1"))
batch <- paseky_batch(targets, inputs, parallel = FALSE)
chosen <- batch$selected_pairs
base::stopifnot(
  base::identical(calls, base::c(1, 2, 0)),
  base::all(batch$log$status == "ok"),
  base::identical(batch$results$HABITAT_CODE, targets$HABITAT_CODE),
  base::is.na(batch$results$ROZLOHA_PASEKY[2]),
  base::nrow(chosen) == 4L,
  base::all(chosen$PAIR[chosen$REGION_ID == "R1"] == "VMB1_VMB2"),
  base::all(chosen$PAIR[chosen$REGION_ID == "R2"] == "VMB2_VMB0")
)
