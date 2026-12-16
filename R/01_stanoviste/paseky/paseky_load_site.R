# Nacteni vsech tri generaci VMB pro vsechny habitaty jedne EVL.
# WKT obalka pokryva vsechny casti lokality a presahuje je o 500 m.
load_paseky_site <- function(data, site_code) {
  site <- dplyr::filter(data$site, .data$SITECODE == .env$site_code)
  if (base::nrow(site) == 0L) {
    base::stop("Neznama lokalita: ", site_code)
  }
  wkt_site <- data$make_wkt_site(site, buffer_m = 500)
  old_wd <- base::setwd(data$repo_root)
  base::on.exit(base::setwd(old_wd))

  add_alias <- function(
      x,
      target,
      candidates,
      object_name,
      required = TRUE
  ) {

    if (target %in% base::names(x)) {
      return(x)
    }

    source <- candidates[
      candidates %in% base::names(x)
    ]

    if (base::length(source) == 0) {

      if (base::isTRUE(required)) {
        base::stop(
          "load_paseky_site(): v `",
          object_name,
          "` nelze vytvorit `",
          target,
          "`. Alternativy: ",
          base::paste(
            candidates,
            collapse = ", "
          ),
          ".",
          call. = FALSE
        )
      }

      return(x)
    }

    x[[target]] <- x[[source[[1]]]]

    x
  }


  normalize_base <- function(
      x,
      object_name
  ) {

    if (!base::inherits(x, "sf")) {
      base::stop(
        "load_paseky_site(): `",
        object_name,
        "` musi byt sf.",
        call. = FALSE
      )
    }

    x <- add_alias(
      x,
      "REGION_ID",
      base::c(
        "REGION_ID.x",
        "REGION_ID_X",
        "REGION_ID.y",
        "REGION_ID_Y"
      ),
      object_name
    )

    x <- add_alias(
      x,
      "DATUM",
      base::c(
        "DATUM.x",
        "DATUM_X",
        "DATUM.y",
        "DATUM_Y"
      ),
      object_name
    )

    if ("HABITAT" %in% base::names(x)) {
      x$HABITAT <- base::as.character(
        x$HABITAT
      )
    }

    if ("BIOTOP" %in% base::names(x)) {
      x$BIOTOP <- base::as.character(
        x$BIOTOP
      )
    }

    if (
      "DATUM" %in% base::names(x) &&
      !base::inherits(
        x$DATUM,
        "Date"
      )
    ) {
      x$DATUM <- base::as.Date(
        x$DATUM
      )
    }

    x
  }


  normalize_update <- function(
      x,
      object_name
  ) {

    if (!base::inherits(x, "sf")) {
      base::stop(
        "load_paseky_site(): `",
        object_name,
        "` musi byt sf.",
        call. = FALSE
      )
    }

    # Pro zachovani stare pasekove logiky preferujeme atributy .x,
    # zejmena ROK_AKT.x, ktery pouzival puvodni n2k_paseky_spat.R.
    x <- add_alias(
      x,
      "REGION_ID",
      base::c(
        "REGION_ID.x",
        "REGION_ID_X",
        "REGION_ID.y",
        "REGION_ID_Y"
      ),
      object_name
    )

    x <- add_alias(
      x,
      "DATUM",
      base::c(
        "DATUM.x",
        "DATUM_X",
        "DATUM.y",
        "DATUM_Y"
      ),
      object_name
    )

    x <- add_alias(
      x,
      "ROK_AKT",
      base::c(
        "ROK_AKT.x",
        "ROK_AKT_X",
        "ROK_AKT.y",
        "ROK_AKT_Y"
      ),
      object_name
    )

    if ("BIOTOP" %in% base::names(x)) {
      x$BIOTOP <- base::as.character(
        x$BIOTOP
      )
    }

    if (
      "DATUM" %in% base::names(x) &&
      !base::inherits(
        x$DATUM,
        "Date"
      )
    ) {
      x$DATUM <- base::as.Date(
        x$DATUM
      )
    }

    x
  }


  vmb1 <- data$load_vmb(vmb_x = 1, wkt_filter = wkt_site)
  vmb2 <- data$load_vmb(vmb_x = 2, wkt_filter = wkt_site)
  vmb0 <- data$load_vmb(vmb_x = 0, wkt_filter = wkt_site)

  base::list(
    site_code = site_code,
    site = site,
    vmb1_base = normalize_base(vmb1$vmb_shp_sjtsk_orig, "VMB1 base"),
    vmb2_base = normalize_base(vmb2$vmb_shp_sjtsk_a1, "VMB2 base"),
    vmb2_update = normalize_update(vmb2$vmb_pb_x_a1, "VMB2 update"),
    vmb0_update = normalize_update(vmb0$vmb_pb_x_akt, "VMB0 update")
  )
}
