# Generate one thin Quarto wrapper page for every statue in the database.
# Run from the project root.

source("R/setup.R")

dir.create(
  "catalogue",
  showWarnings = FALSE
)

statue_ids <- statues |>
  dplyr::filter(
    !is.na(statue_id),
    statue_id != ""
  ) |>
  dplyr::distinct(statue_id) |>
  dplyr::pull(statue_id)

for (statue_id in statue_ids) {

  filename <- paste0(
    stringr::str_replace_all(
      statue_id,
      " ",
      "-"
    ),
    ".qmd"
  )

  page <- c(
    "---",
    paste0('title: "', statue_id, '"'),
    "params:",
    paste0('  statue_id: "', statue_id, '"'),
    "---",
    "",
    "{{< include ../_statue_page.qmd >}}"
  )

  writeLines(
    page,
    file.path(
      "catalogue",
      filename
    )
  )
}

message(
  "Generated ",
  length(statue_ids),
  " catalogue pages in catalogue/."
)
