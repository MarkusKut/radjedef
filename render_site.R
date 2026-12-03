# Refresh all computational results
unlink("_freeze", recursive = TRUE)

# Render the entire website and all configured publication formats
quarto::quarto_render(
  cache_refresh = TRUE
)


#Render only one page:
quarto::quarto_render(
  "label_template.qmd",
  cache_refresh = TRUE
)

# source("render_site.R")
# source("R/build_data.R")


# source("generate_statue_pages.R")