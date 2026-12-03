# Shared functions for the Radjedef statue catalogue.
# Source this after R/setup.R.

statue_match <- function(x, statue_id) {
  stringr::str_detect(
    dplyr::coalesce(as.character(x), ""),
    stringr::fixed(statue_id)
  )
}

format_dimensions_pub <- function(dim_1_cm, dim_2_cm, dim_3_cm) {
  ok <- !is.na(dim_1_cm) & !is.na(dim_2_cm) & !is.na(dim_3_cm)

  result <- rep(NA_character_, length(dim_1_cm))

  result[ok] <- paste0(
    sprintf("%.1f", as.numeric(dim_1_cm[ok])), " × ",
    sprintf("%.1f", as.numeric(dim_2_cm[ok])), " × ",
    sprintf("%.1f", as.numeric(dim_3_cm[ok])), " cm"
  )

  result
}

build_statue_catalogue <- function(fragments, statue_id) {

  selected_ids <- fragments |>
    dplyr::filter(
      statue_match(statue_assignment_raw, statue_id) |
        statue_match(prob_statue_assignment, statue_id)
    ) |>
    dplyr::distinct(record_id)

  catalogue <- fragments |>
    dplyr::inner_join(
      selected_ids,
      by = "record_id"
    ) |>
    # Preserve the logic of the original catalogue.qmd:
    # probable-only assignments are listed separately below.
    dplyr::filter(
      !statue_match(prob_statue_assignment, statue_id)
    ) |>
    dplyr::arrange(
      stringr::str_rank(num_inv_canonical, numeric = TRUE)
    ) |>
    dplyr::mutate(
      dimensions_pub = format_dimensions_pub(
        dim_1_cm,
        dim_2_cm,
        dim_3_cm
      )
    )

  further_fragments <- fragments |>
    dplyr::semi_join(
      selected_ids,
      by = "record_id"
    ) |>
    dplyr::filter(included == "no") |>
    dplyr::arrange(
      stringr::str_rank(num_inv_canonical, numeric = TRUE)
    )

  probable_fragments <- fragments |>
    dplyr::filter(
      statue_match(prob_statue_assignment, statue_id)
    ) |>
    dplyr::arrange(
      stringr::str_rank(num_inv_canonical, numeric = TRUE)
    )
  

  list(
    selected_ids = selected_ids,
    catalogue = catalogue,
    further_fragments = further_fragments,
    probable_fragments = probable_fragments
  )
}

# Paths emitted into Quarto markdown should be project-root resources.
# R itself still reads normal project-relative paths such as statues/Statue-H/...
quarto_resource_path <- function(path) {
  path <- gsub("\\\\", "/", path)
  paste0("/", sub("^/+", "", path))
}
