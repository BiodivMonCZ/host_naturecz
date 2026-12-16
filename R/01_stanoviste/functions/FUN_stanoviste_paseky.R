# FUN_stanoviste_paseky.R
#
# Pasekove parametry pro jednu kombinaci site x habitat.
#
# Porovna tri dvojice mistnich vyrezu. Datum a priorita urci vysledny
# par pro kazdou kombinaci SITECODE x HABITAT_CODE x REGION_ID.
#
# return_selected_pairs = TRUE vrati vedle agregovaneho vysledku take
# skutecne zvoleny par pro kazdy REGION_ID.

is_paseky_forest <- function(hab_code) {
  base::substr(base::as.character(hab_code), 1L, 1L) %in% base::c("9", "L")
}

stanoviste_paseky <- function(
    hab_code,
    site_code,
    site,
    vmb1_base,
    vmb2_base,
    vmb2_update,
    vmb0_update,
    return_selected_pairs = FALSE,
    habitat_col = "HABITAT",
    biotop_col = "BIOTOP",
    share_col = "STEJ_PR",
    segment_id_col = "SEGMENT_ID",
    region_id_col = "REGION_ID",
    date_col = "DATUM",
    update_year_col = "ROK_AKT"
) {
  
  hab_code <- base::as.character(
    hab_code
  )
  
  site_code <- base::as.character(
    site_code
  )
  
  
  empty_selected_pairs <- function() {
    tibble::tibble(
      SITECODE = character(),
      HABITAT_CODE = character(),
      REGION_ID = character(),
      PAIR = character(),
      DATUM_OLD = base::as.Date(character()),
      DATUM_NEW = base::as.Date(character()),
      PAIR_PRIORITY = integer()
    )
  }
  
  
  return_result <- function(
    result,
    selected
  ) {
    
    if (base::isTRUE(return_selected_pairs)) {
      return(
        base::list(
          result = result,
          selected_pairs = selected
        )
      )
    }
    
    result
  }
  
  
  # ---------------------------------------------------------------------------
  # 0. Nelesni habitat
  # ---------------------------------------------------------------------------
  
  if (!is_paseky_forest(hab_code)) {
    result <- paseky_sum(
      hab_code = hab_code,
      site_code = site_code,
      paseky_detail = NULL
    )
    
    return(
      return_result(
        result,
        empty_selected_pairs()
      )
    )
  }
  
  
  calculate_pair <- function(old, new, pair) {
    paseky_spat(
      hab_code = hab_code,
      site_code = site_code,
      site = site,
      vmb_old = old,
      vmb_new = new,
      pair = pair,
      habitat_col = habitat_col,
      biotop_col = biotop_col,
      share_col = share_col,
      segment_id_col = segment_id_col,
      region_id_col = region_id_col,
      date_col = date_col,
      update_year_col = update_year_col
    )
  }

  detail_list <- base::Filter(
    Negate(
      base::is.null
    ),
    base::list(
      calculate_pair(vmb2_base, vmb0_update, "VMB2_VMB0"),
      calculate_pair(vmb1_base, vmb2_update, "VMB1_VMB2"),
      calculate_pair(vmb1_base, vmb0_update, "VMB1_VMB0")
    )
  )
  
  
  if (base::length(detail_list) == 0) {
    
    result <- paseky_sum(
      hab_code = hab_code,
      site_code = site_code,
      paseky_detail = NULL
    )
    
    return(
      return_result(
        result,
        empty_selected_pairs()
      )
    )
  }
  
  
  all_detail <- dplyr::bind_rows(
    detail_list
  )
  
  
  # ---------------------------------------------------------------------------
  # 5. Definitivni vyber paru podle SITE x HABITAT x REGION_ID
  # ---------------------------------------------------------------------------
  #
  # Reprodukce stareho n2k_paseky_latest.R:
  #   group_by(sitecode, habitat, region_id, pair)
  #   max(datum_new), max(datum_old)
  #   pouze datum_new > datum_old
  #   priorita paru
  #   group_by(sitecode, habitat, region_id)
  #   slice(1)
  
  max_date_safe <- function(x) {
    
    x <- base::as.Date(
      x
    )
    
    if (
      base::length(x) == 0 ||
      base::all(
        base::is.na(x)
      )
    ) {
      return(
        base::as.Date(NA)
      )
    }
    
    base::max(
      x,
      na.rm = TRUE
    )
  }
  
  
  pair_summary <- all_detail |>
    sf::st_drop_geometry() |>
    dplyr::group_by(
      SITECODE,
      HABITAT_CODE,
      REGION_ID,
      PAIR
    ) |>
    dplyr::summarise(
      DATUM_NEW = max_date_safe(
        DATUM_NEW
      ),
      DATUM_OLD = max_date_safe(
        DATUM_OLD
      ),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      HAS_UPDATE =
        !base::is.na(DATUM_NEW) &
        !base::is.na(DATUM_OLD) &
        DATUM_NEW > DATUM_OLD,
      
      PAIR_PRIORITY = dplyr::case_when(
        PAIR == "VMB2_VMB0" ~ 1L,
        PAIR == "VMB1_VMB2" ~ 2L,
        PAIR == "VMB1_VMB0" ~ 3L,
        TRUE ~ 999L
      )
    )
  
  
  latest_choice <- pair_summary |>
    dplyr::filter(
      HAS_UPDATE
    ) |>
    dplyr::group_by(
      SITECODE,
      HABITAT_CODE,
      REGION_ID
    ) |>
    dplyr::arrange(
      PAIR_PRIORITY,
      dplyr::desc(
        DATUM_NEW
      ),
      dplyr::desc(
        DATUM_OLD
      ),
      .by_group = TRUE
    ) |>
    dplyr::slice(1) |>
    dplyr::ungroup() |>
    dplyr::select(
      SITECODE,
      HABITAT_CODE,
      REGION_ID,
      PAIR,
      DATUM_OLD,
      DATUM_NEW,
      PAIR_PRIORITY
    )
  
  
  if (base::nrow(latest_choice) == 0) {
    
    result <- paseky_sum(
      hab_code = hab_code,
      site_code = site_code,
      paseky_detail = NULL
    )
    
    return(
      return_result(
        result,
        latest_choice
      )
    )
  }
  
  
  selected_keys <- base::paste(
    latest_choice$REGION_ID,
    latest_choice$PAIR,
    sep = "\r"
  )
  
  
  paseky_detail <- all_detail |>
    dplyr::mutate(
      .PAIR_KEY = base::paste(
        REGION_ID,
        PAIR,
        sep = "\r"
      )
    ) |>
    dplyr::filter(
      .PAIR_KEY %in% selected_keys
    ) |>
    dplyr::select(
      -.PAIR_KEY
    )
  
  
  # ---------------------------------------------------------------------------
  # 6. Agregace na site x habitat
  # ---------------------------------------------------------------------------
  
  result <- paseky_sum(
    hab_code = hab_code,
    site_code = site_code,
    paseky_detail = paseky_detail
  )
  
  
  return_result(
    result,
    latest_choice
  )
}
