# Spuštění z kořene repozitáře, bez síťových dat AOPK.
base::local({
  base::sys.source("R/01_stanoviste/orchestrator/stanoviste_central_orchestrator.R",
                   envir = base::environment())
  base::sys.source("R/01_stanoviste/functions/FUN_stanoviste_batch.R",
                   envir = base::environment())

  rectangles <- sf::st_as_sfc(base::c(
    "POLYGON ((0 0,10 0,10 10,0 10,0 0))",
    "POLYGON ((5 0,15 0,15 10,5 10,5 0))",
    "POLYGON ((30 0,40 0,40 10,30 10,30 0))"
  ), crs = 5514)
  site <- sf::st_sf(SITECODE = base::c("A", "A", "B"), SHAPE_AREA = 100,
                    geometry = rectangles)
  vmb <- sf::st_sf(HABITAT = "6510", OBJECTID = 1:3, STEJ_PR = 50,
                   geometry = rectangles)
  inputs <- base::list(site = site, vmb = vmb)
  a <- stanoviste_site_data(inputs, "A")
  target <- stanoviste_vmb_target(a$vmb, sf::st_geometry(a$site), "6510")
  absent <- stanoviste_vmb_target(a$vmb, sf::st_geometry(a$site), "9110")
  base::stopifnot(
    base::nrow(a$site) == 1L, a$site$SHAPE_AREA == 150,
    base::identical(base::sort(target$VMB_OBJECTID), 1:2),
    base::all(target$plo_bio_m2_site == 50), base::nrow(absent) == 0L
  )

  # Prokládané vstupní řádky: příprava jednou na lokalitu, původní pořadí výsledků.
  prepare <- stanoviste_site_data
  visited <- base::character()
  stanoviste_site_data <- function(data, site_code) {
    visited <<- base::c(visited, site_code)
    prepare(data, site_code)
  }
  stanoviste_eval <- function(hab_code, site_code, data, tables, return_components) {
    base::stopifnot(base::identical(data$site$SITECODE, site_code))
    tibble::tibble(SITECODE = site_code, HABITAT_CODE = hab_code)
  }
  targets <- tibble::tibble(SITECODE = base::c("A", "B", "A"),
                            HABITAT_CODE = base::c("6510", "6510", "9110"))
  batch <- stanoviste_batch(targets, inputs, base::list(), parallel = FALSE,
                            stop_on_error = TRUE)
  base::stopifnot(
    base::identical(base::sort(visited), base::c("A", "B")),
    base::identical(batch$results$SITECODE, targets$SITECODE),
    base::identical(batch$results$HABITAT_CODE, targets$HABITAT_CODE)
  )
})
