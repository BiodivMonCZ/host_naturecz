# Z kořene repozitáře: base::source("tests/skripty/TEST_NDOP_filtr_druhu.R")
# Syntetická data bez přístupu k NDOP. Náhrady výpočtů zůstanou uvnitř testu.
base::local({
  base::sys.source("R/01_stanoviste/functions/FUN_stanoviste_batch.R",
                   envir = base::environment())
  points <- function(x) {
    sf::st_as_sf(base::data.frame(id = base::seq_along(x), x = x - 750000, y = -1000000),
                 coords = base::c("x", "y"), crs = 5514)
  }
  sites <- points(base::c(0, 2000, 2700, 8000))
  sites$SITECODE <- base::c("A", "A", "B", "C")
  data <- base::list(site = sf::st_buffer(sites, 10), vmb_root = base::getwd())
  # Hranice obálky A, mezera mezi částmi A, překryv A/B, duplicita a vzdálená C.
  layer <- points(base::c(-510, -511, 1000, 2300, 2300, 3000, 5000, 8000))
  tables <- base::list(red_list_species = layer,
                       invasive_species = sf::st_transform(layer[-1, ], 4326),
                       expansive_species = layer[0, ], paseky = "beze změny")
  part <- stanoviste_species_subset(data, tables, base::c("A", "B"))
  base::stopifnot(
    base::identical(part$red_list_species$id, base::c(1L, 3L, 4L, 5L, 6L)),
    base::identical(part$invasive_species$id, 3:6),
    base::identical(sf::st_crs(part$invasive_species), sf::st_crs(tables$invasive_species)),
    base::identical(part$expansive_species, tables$expansive_species),
    base::identical(part$paseky, tables$paseky),
    base::identical(stanoviste_species_subset(data, tables, "C")$red_list_species$id, 8L),
    base::nrow(tables$red_list_species) == 8L
  )

  # Ověříme i to, jaké záznamy obdrží výpočet uvnitř workeru.
  stanoviste_site_data <- function(data, site_code) data
  stanoviste_eval <- function(hab_code, site_code, data, tables, return_components) {
    base::data.frame(ids = base::paste(tables$red_list_species$id, collapse = ","))
  }
  targets <- base::data.frame(SITECODE = base::c("B", "A", "A"),
                              HABITAT_CODE = base::c("91E0", "6510", "91F0"))
  plans <- base::c("sequential", "multisession")
  if (future::supportsMulticore()) plans <- base::c(plans, "multicore")
  for (plan in plans) {
    result <- stanoviste_batch(targets, data, tables, parallel = TRUE, workers = 2L,
                              parallel_plan = plan, stop_on_error = TRUE)
    base::stopifnot(base::identical(result$results$ids, base::rep("1,3,4,5,6", 3L)))
  }
  base::message("Předfiltrace NDOP a předání workerům jsou v pořádku.")
})
