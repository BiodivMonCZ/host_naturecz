# paseky_load_inputs.R
#
# Nacteni vstupu pro samostatny workflow pasek.
#
# Spolecna data obsahuji EVL a seznam cilovych kombinaci.
# Tri generace VMB se nactou az ve funkci load_paseky_site().
#
# Vystup:
#   list(
#     data = ...,
#     targets = ...,
#     manifest = ...,
#     config_env = ...   # volitelne
#   )

load_paseky_inputs <- function(
    repo_root = ".",
    targets = NULL,
    config_env = NULL,
    keep_config_env = FALSE
) {

  repo_root <- base::normalizePath(
    repo_root,
    winslash = "/",
    mustWork = TRUE
  )

  old_wd <- base::getwd()

  base::on.exit(
    base::setwd(old_wd),
    add = TRUE
  )

  base::setwd(repo_root)

  # ---------------------------------------------------------------------------
  # 1. Config
  # ---------------------------------------------------------------------------

  # Samostatne prostredi zabrani prenosu cele konfigurace na paralelni workery.
  loader_env <- base::new.env(parent = base::globalenv())
  loader_env$`%>%` <- magrittr::`%>%`
  base::sys.source("R/00_config/make_wkt_site.R", envir = loader_env)
  if (base::is.null(config_env)) {
    base::sys.source("R/00_config/load_vmb.R", envir = loader_env)
  } else {
    loader_env$load_vmb <- base::get("load_vmb", envir = config_env, inherits = FALSE)
  }

  if (base::is.null(config_env)) {

    config_env <- base::new.env(
      parent = base::globalenv()
    )

    config_files <- base::c(
      "R/00_config/00_n2k_config.R",
      "R/00_config/03_n2k_data_stanoviste.R"
    )

    missing_files <- config_files[
      !base::file.exists(config_files)
    ]

    if (base::length(missing_files) > 0) {
      base::stop(
        "load_paseky_inputs(): chybi soubory: ",
        base::paste(
          missing_files,
          collapse = ", "
        ),
        call. = FALSE
      )
    }

    base::invisible(
      base::lapply(
        config_files,
        FUN = function(file) {
          base::message(
            "Sourcing: ",
            file
          )

          base::sys.source(
            file,
            envir = config_env
          )
        }
      )
    )
  }

  # ---------------------------------------------------------------------------
  # 2. Pomocne funkce
  # ---------------------------------------------------------------------------

  resolve_object <- function(
      candidates,
      label
  ) {

    found <- candidates[
      base::vapply(
        candidates,
        FUN = function(x) {
          base::exists(
            x,
            envir = config_env,
            inherits = FALSE
          )
        },
        FUN.VALUE = base::logical(1)
      )
    ]

    if (base::length(found) == 0) {
      base::stop(
        "load_paseky_inputs(): nepodarilo se najit `",
        label,
        "`. Hledane objekty: ",
        base::paste(
          candidates,
          collapse = ", "
        ),
        ".",
        call. = FALSE
      )
    }

    selected <- found[[1]]

    base::list(
      name = selected,
      value = base::get(
        selected,
        envir = config_env,
        inherits = FALSE
      )
    )
  }


  normalize_targets <- function(x) {

    if (!base::is.data.frame(x)) {
      base::stop(
        "load_paseky_inputs(): `targets` musi byt data.frame/tibble.",
        call. = FALSE
      )
    }

    site_candidates <- base::c(
      "SITECODE",
      "site_code",
      "sitecode",
      "SITE_CODE",
      "kod_chu"
    )

    habitat_candidates <- base::c(
      "HABITAT_CODE",
      "habitat_code",
      "HABITAT",
      "habitat",
      "sdf_code"
    )

    site_col <- site_candidates[
      site_candidates %in% base::names(x)
    ][1]

    habitat_col <- habitat_candidates[
      habitat_candidates %in% base::names(x)
    ][1]

    if (
      base::length(site_col) == 0 ||
      base::is.na(site_col)
    ) {
      base::stop(
        "load_paseky_inputs(): v target tabulce nebyl nalezen sloupec ",
        "site. Dostupne sloupce: ",
        base::paste(
          base::names(x),
          collapse = ", "
        ),
        call. = FALSE
      )
    }

    if (
      base::length(habitat_col) == 0 ||
      base::is.na(habitat_col)
    ) {
      base::stop(
        "load_paseky_inputs(): v target tabulce nebyl nalezen sloupec ",
        "habitatu. Dostupne sloupce: ",
        base::paste(
          base::names(x),
          collapse = ", "
        ),
        call. = FALSE
      )
    }

    x |>
      dplyr::transmute(
        SITECODE = base::as.character(
          .data[[site_col]]
        ),
        HABITAT_CODE = base::as.character(
          .data[[habitat_col]]
        )
      ) |>
      dplyr::filter(
        !base::is.na(SITECODE),
        !base::is.na(HABITAT_CODE),
        base::nzchar(SITECODE),
        base::nzchar(HABITAT_CODE)
      ) |>
      dplyr::distinct()
  }

  # ---------------------------------------------------------------------------
  # 3. Site + targets
  # ---------------------------------------------------------------------------

  site_res <- resolve_object(
    base::c(
      "evl",
      "evl_sjtsk"
    ),
    "vrstva EVL"
  )

  site <- site_res$value

  if (!base::inherits(site, "sf")) {
    base::stop(
      "load_paseky_inputs(): vrstva EVL musi byt sf.",
      call. = FALSE
    )
  }

  if (base::is.null(targets)) {

    targets_res <- resolve_object(
      base::c(
        "sites_habitats",
        "sites_habitats_evl"
      ),
      "kombinace site x habitat"
    )

    targets_source_name <- targets_res$name
    targets <- targets_res$value

  } else {

    targets_source_name <- "argument targets"
  }

  targets <- normalize_targets(
    targets
  )

  data <- base::list(
    site = site,
    repo_root = repo_root,
    load_vmb = loader_env$load_vmb,
    make_wkt_site = loader_env$make_wkt_site
  )
  manifest <- tibble::tibble(
    target = base::c("data$site", "targets"),
    source = base::c(site_res$name, targets_source_name)
  )

  result <- base::list(
    data = data,
    targets = targets,
    manifest = manifest
  )

  if (base::isTRUE(keep_config_env)) {
    result$config_env <- config_env
  }

  result
}
