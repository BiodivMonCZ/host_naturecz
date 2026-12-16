# stanoviste_central_orchestrator.R
#
# Centralni orchestrator hlavniho workflow hodnoceni stanovist.
#
# stanoviste_eval():
#   - zavola validaci vstupu,
#   - vybere odpovidajici radek z hotove tabulky pasek,
#   - spusti klicove, druhove a prostorove parametry,
#   - overi konzistenci dilcich vystupu,
#   - spoji je do jednoho radku.

# Připraví jedinou geometrii území a lokální VMB pro všechny jeho habitaty.
stanoviste_site_data <- function(data, site_code) {
  site <- dplyr::filter(data$site, SITECODE == site_code)
  if (base::nrow(site) == 0L) base::stop("Neznámá lokalita: ", site_code)

  crs <- if (base::is.null(data$vmb)) 5514 else sf::st_crs(data$vmb)
  site <- sf::st_make_valid(sf::st_transform(site, crs))
  if (base::nrow(site) > 1L) {
    boundary <- sf::st_union(sf::st_geometry(site))
    site <- site[1L, , drop = FALSE]
    sf::st_geometry(site) <- boundary
    site$SHAPE_AREA <- units::drop_units(sf::st_area(site))
  }
  data$site <- site

  if (base::is.null(data$vmb) && !base::is.null(data$vmb_root)) {
    old_wd <- base::setwd(data$vmb_root)
    base::on.exit(base::setwd(old_wd), add = TRUE)
    # Také na multisession workeru musí být dostupná roura původní load_vmb().
    `%>%` <- magrittr::`%>%`
    base::sys.source("R/00_config/make_wkt_site.R", envir = base::environment())
    base::sys.source("R/00_config/load_vmb.R", envir = base::environment())
    wkt <- make_wkt_site(site, buffer_m = 500)
    vmb0 <- load_vmb(vmb_x = 0, wkt_filter = wkt)
    data$vmb <- stanoviste_normalize_vmb(vmb0$vmb_shp_sjtsk_akt)
  }
  data
}

# Jediný přesný ořez pro kombinaci lokalita × habitat. Ponechá atributy VMB.
stanoviste_vmb_target <- function(vmb, site_geom, hab_code) {
  target <- dplyr::filter(vmb, HABITAT == hab_code)
  if (base::nrow(target)) {
    target <- sf::st_intersection(sf::st_make_valid(target), site_geom)
    target <- target[sf::st_dimension(target) %in% 2L, , drop = FALSE]
  }
  if (base::nrow(target)) {
    target <- sf::st_collection_extract(target, "POLYGON", warn = FALSE)
  }
  target |>
    dplyr::mutate(
      AREA_real = units::drop_units(sf::st_area(geometry)),
      plo_bio_m2_site = STEJ_PR / 100 * AREA_real,
      VMB_OBJECTID = OBJECTID
    ) |>
    dplyr::filter(AREA_real > 0)
}

stanoviste_eval <- function(
    hab_code,
    site_code,
    data,
    tables,
    return_components = FALSE
) {
  
  # ---------------------------------------------------------------------------
  # 1. Validace vstupu
  # ---------------------------------------------------------------------------
  
  if (
    !base::exists(
      "stanoviste_validate_inputs",
      mode = "function",
      inherits = TRUE
    )
  ) {
    base::stop(
      "stanoviste_eval(): neni nactena funkce `stanoviste_validate_inputs()`.",
      call. = FALSE
    )
  }
  
  if (base::is.null(data$vmb) || base::nrow(data$site) != 1L ||
      !base::isTRUE(sf::st_crs(data$site) == sf::st_crs(data$vmb))) {
    data <- stanoviste_site_data(data, site_code)
  }

  stanoviste_validate_inputs(
    hab_code = hab_code,
    site_code = site_code,
    data = data,
    tables = tables
  )
  
  hab_code <- base::as.character(
    hab_code
  )
  
  site_code <- base::as.character(
    site_code
  )
  
  # ---------------------------------------------------------------------------
  # 2. Pomocne funkce pro beh komponent
  # ---------------------------------------------------------------------------
  
  run_component <- function(
    component_name,
    expr
  ) {
    
    base::tryCatch(
      expr,
      error = function(e) {
        base::stop(
          "stanoviste_eval(): chyba v `",
          component_name,
          "` pro ",
          site_code,
          " x ",
          hab_code,
          ": ",
          base::conditionMessage(e),
          call. = FALSE
        )
      }
    )
  }
  
  
  check_one_row <- function(
    x,
    component_name
  ) {
    
    if (!base::is.data.frame(x)) {
      base::stop(
        "stanoviste_eval(): `",
        component_name,
        "` nevratil tabulkovy objekt.",
        call. = FALSE
      )
    }
    
    if (base::nrow(x) != 1) {
      base::stop(
        "stanoviste_eval(): `",
        component_name,
        "` musi vratit prave 1 radek, ale vratil ",
        base::nrow(x),
        ".",
        call. = FALSE
      )
    }
    
    required_cols <- base::c(
      "SITECODE",
      "HABITAT_CODE"
    )
    
    missing_cols <- base::setdiff(
      required_cols,
      base::names(x)
    )
    
    if (base::length(missing_cols) > 0) {
      base::stop(
        "stanoviste_eval(): v `",
        component_name,
        "` chybi sloupce: ",
        base::paste(
          missing_cols,
          collapse = ", "
        ),
        call. = FALSE
      )
    }
    
    if (
      !base::identical(
        base::as.character(
          x$SITECODE[[1]]
        ),
        site_code
      )
    ) {
      base::stop(
        "stanoviste_eval(): `",
        component_name,
        "` vratil jiny SITECODE nez pozadovany.",
        call. = FALSE
      )
    }
    
    if (
      !base::identical(
        base::as.character(
          x$HABITAT_CODE[[1]]
        ),
        hab_code
      )
    ) {
      base::stop(
        "stanoviste_eval(): `",
        component_name,
        "` vratil jiny HABITAT_CODE nez pozadovany.",
        call. = FALSE
      )
    }
    
    base::invisible(TRUE)
  }
  
  # ---------------------------------------------------------------------------
  # 3. Paseky - hotovy vstup
  # ---------------------------------------------------------------------------
  
  paseky <- tables$paseky |>
    dplyr::filter(
      base::as.character(SITECODE) == site_code,
      base::as.character(HABITAT_CODE) == hab_code
    ) |>
    dplyr::mutate(
      SITECODE = base::as.character(
        SITECODE
      ),
      HABITAT_CODE = base::as.character(
        HABITAT_CODE
      )
    )
  
  check_one_row(
    paseky,
    "tables$paseky"
  )
  
  # ---------------------------------------------------------------------------
  # 4. Klicove parametry - reprezentativni zaklad vysledku
  # ---------------------------------------------------------------------------
  
  site_geom <- sf::st_geometry(data$site)
  vmb_target <- stanoviste_vmb_target(data$vmb, site_geom, hab_code)

  klic <- run_component(
    "stanoviste_klic",
    stanoviste_klic(
      hab_code = hab_code,
      site_code = site_code,
      vmb = data$vmb,
      vmb_target = vmb_target,
      site = data$site,
      paseky = paseky,
      habitat_areas = tables$habitat_areas
    )
  )
  
  check_one_row(
    klic,
    "stanoviste_klic"
  )
  
  # ---------------------------------------------------------------------------
  # 5. Druhove parametry
  # ---------------------------------------------------------------------------
  
  druhy <- run_component(
    "stanoviste_druhy",
    stanoviste_druhy(
      hab_code = hab_code,
      site_code = site_code,
      vmb = data$vmb,
      vmb_target = vmb_target,
      site = data$site,
      paseky = paseky,
      red_list_species = tables$red_list_species,
      invasive_species = tables$invasive_species,
      expansive_species = tables$expansive_species
    )
  )
  
  check_one_row(
    druhy,
    "stanoviste_druhy"
  )
  
  # ---------------------------------------------------------------------------
  # 6. Prostorove parametry
  # ---------------------------------------------------------------------------
  
  prostor <- run_component(
    "stanoviste_prostor",
    stanoviste_prostor(
      hab_code = hab_code,
      site_code = site_code,
      vmb = data$vmb,
      vmb_target = vmb_target,
      site = data$site,
      paseky = paseky,
      minimisize = tables$minimisize,
      site_geom = site_geom,
      czechia_line = data$czechia_line
    )
  )
  
  check_one_row(
    prostor,
    "stanoviste_prostor"
  )
  
  # ---------------------------------------------------------------------------
  # 7. Kontrola vzajemne konzistence dilcich vypoctu
  # ---------------------------------------------------------------------------
  
  component_areas <- base::c(
    KLIC = base::as.numeric(
      klic$ROZLOHA[[1]]
    ),
    DRUHY = base::as.numeric(
      druhy$ROZLOHA[[1]]
    ),
    PROSTOR = base::as.numeric(
      prostor$ROZLOHA[[1]]
    )
  )
  
  area_values <- component_areas[
    !base::is.na(component_areas) &
      base::is.finite(component_areas)
  ]
  
  if (
    base::length(area_values) > 1 &&
    base::diff(
      base::range(area_values)
    ) > 1e-6
  ) {
    base::stop(
      "stanoviste_eval(): dilci funkce vratily rozdilnou `ROZLOHA`: ",
      base::paste(
        base::names(component_areas),
        component_areas,
        sep = "=",
        collapse = ", "
      ),
      call. = FALSE
    )
  }
  
  if (
    "PASEKY_AREA_HA" %in% base::names(klic) &&
    "ROZLOHA_PASEKY" %in% base::names(paseky)
  ) {
    
    klic_paseky <- base::as.numeric(
      klic$PASEKY_AREA_HA[[1]]
    )
    
    paseky_area <- base::as.numeric(
      paseky$ROZLOHA_PASEKY[[1]]
    )
    
    if (
      !base::is.na(klic_paseky) &&
      !base::is.na(paseky_area) &&
      base::abs(
        klic_paseky - paseky_area
      ) > 1e-8
    ) {
      base::stop(
        "stanoviste_eval(): `PASEKY_AREA_HA` z KLIC se neshoduje ",
        "s `ROZLOHA_PASEKY` z tabulky pasek.",
        call. = FALSE
      )
    }
  }
  
  # ---------------------------------------------------------------------------
  # 8. Spojeni vysledku
  # ---------------------------------------------------------------------------
  
  druhy_join <- druhy |>
    dplyr::select(
      SITECODE,
      HABITAT_CODE,
      RED_LIST,
      INVASIVE,
      EXPANSIVE,
      RED_LIST_SPECIES,
      INVASIVE_LIST,
      EXPANSIVE_LIST
    )
  
  prostor_join <- prostor |>
    dplyr::select(
      SITECODE,
      HABITAT_CODE,
      MINIMIAREAL,
      MINIMIAREAL_JADRA,
      MINIMIAREAL_HODNOTA,
      MOZAIKA_VNEJSI,
      MOZAIKA_VNITRNI,
      MOZAIKA_FIN,
      PERC_SPAT
    )
  
  paseky_join <- paseky |>
    dplyr::select(
      SITECODE,
      HABITAT_CODE,
      ROZLOHA_HOLINY,
      POCET_SEGMENTU_PASEKY
    )
  
  result <- klic |>
    dplyr::left_join(
      druhy_join,
      by = base::c(
        "SITECODE",
        "HABITAT_CODE"
      )
    ) |>
    dplyr::left_join(
      prostor_join,
      by = base::c(
        "SITECODE",
        "HABITAT_CODE"
      )
    ) |>
    dplyr::left_join(
      paseky_join,
      by = base::c(
        "SITECODE",
        "HABITAT_CODE"
      )
    ) |>
    dplyr::distinct()
  
  if (base::nrow(result) != 1) {
    base::stop(
      "stanoviste_eval(): po spojeni komponent nevznikl prave jeden radek.",
      call. = FALSE
    )
  }
  
  # ---------------------------------------------------------------------------
  # 9. Vystup
  # ---------------------------------------------------------------------------
  
  if (base::isTRUE(return_components)) {
    
    return(
      base::list(
        result = result,
        paseky = paseky,
        klic = klic,
        druhy = druhy,
        prostor = prostor
      )
    )
  }
  
  result
}
