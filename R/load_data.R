load_radjedef_data <- function(
    xlsx = "radjedef_database.xlsx"
) {
  
  fragments <- readxl::read_excel(
    xlsx,
    sheet = "fragments"
  ) |>
    dplyr::mutate(
      
      dimensions_pub = dplyr::if_else(
        !is.na(dim_1_cm) &
          !is.na(dim_2_cm) &
          !is.na(dim_3_cm),
        
        sprintf(
          "%.1f × %.1f × %.1f cm",
          dim_1_cm,
          dim_2_cm,
          dim_3_cm
        ),
        
        NA_character_
      )
    )
  
  statues <- readxl::read_excel(
    xlsx,
    sheet = "statues"
  )
  
  locations <- readxl::read_excel(
    xlsx,
    sheet = "locations"
  )
  
  
  list(
    fragments = fragments,
    statues = statues,
    locations = locations
  )
}