source("R/load_data.R")

db <- load_radjedef_data()

dir.create(
  "_generated",
  showWarnings = FALSE
)

saveRDS(
  db,
  "_generated/radjedef.rds"
)