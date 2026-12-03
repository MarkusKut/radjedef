#  Radjedef fragments: Excel + R + SQLite workflow
# Run this file from the folder that contains radjedef_database_starter.xlsx.
# Required CRAN packages:
required <- c("readxl", "dplyr", "tidyr", "stringr", "readr",
              "purrr", "ggplot2", "DBI", "RSQLite", "lubridate", "plotly", "ggcube")
missing <- setdiff(required, rownames(installed.packages()))
if (length(missing) > 0) {
  stop("Install missing packages first: install.packages(c(",
       paste(sprintf('"%s"', missing), collapse = ", "), "))")
}

statue_assignment_raw_sep = c("Statue F")

# Packages
library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(readr)
library(purrr)
library(ggplot2)
library(DBI)
library(RSQLite)
library(stringi)
library(ggcube)
library(lubridate)
library(plotly)


xlsx <- "radjedef_database.xlsx"
out_dir <- "output"
dir.create(out_dir, showWarnings = FALSE)


fragments <- read_excel(xlsx, sheet = "fragments")
statues <- read_excel(xlsx, sheet = "statues")

inventaire_shuk <- read_excel("~/Documents/Arbeit/Redjedef/Radjedef/ressources/inventaire_shuk.xlsx")



selected_ids <- fragments %>%
  filter(str_detect(statue_assignment_raw, statue_assignment_raw_sep) |
           str_detect(prob_statue_assignment, statue_assignment_raw_sep)) %>%
  distinct(record_id)


catalogue <- fragments |>
  inner_join(
    selected_ids,
    by = c("record_id")
  ) |> 
  filter(!grepl(statue_assignment_raw_sep, prob_statue_assignment)) %>%
  arrange(num_inv_canonical, .locale = "C") |>
  mutate(
    dimensions_pub = if_else(
      !is.na(dim_1_cm) &
        !is.na(dim_2_cm) &
        !is.na(dim_3_cm),
      
      paste0(
        format(dim_1_cm, digits = 2), " × ",
        format(dim_2_cm, digits = 2), " × ",
        format(dim_3_cm, digits = 2), " cm"
      ),
      
      NA_character_
    )
  ) 



catalogue <- 
  catalogue %>%
  filter(included == "yes") %>%
  drop_na(included)

  for (i in seq_len(nrow(catalogue))) {
    
    x <- catalogue %>%
      filter(
        record_id == "F0858"
      ) %>% first()
    
    
    if(!is.na(x$glued_together)) {
      
      if(!str_detect(x$glued_together, ";")) {

        "hello"

      } else {
      
    glued_id <- stringr::str_split_1(x$glued_together, fixed("; ")) %>%
      str_sort(numeric = TRUE)
    
    cat(
      "glued with:",
      paste0(glued_id[!str_detect(glued_id, fixed(x$num_inv_canonical))], collapse = ", ")
    )
    
    glued_id[1] == x$num_inv_canonical
    
      }
      
    } else {
      
      NA
      
    }
    
    
    
    cat(
      "#### ",
      x$num_inv_canonical,
      "\n\n",
      sep = ""
    )
    
    
    x$statue_assignment_raw
    
    if ( str_detect(x$statue_assignment_raw, fixed("/")) == TRUE ) {
      
      statue_id_split <- str_split_1(x$statue_assignment_raw, fixed(" / "))
      
      cat(
        "#### ",
        x$num_inv_canonical,
        " (alternative: ",
        paste0(statue_id_split[!str_detect(statue_id_split, fixed(statue_assignment_raw_sep))], collapse = ", "),
        "\n\n",
        sep = ""
      )

    }
    
    paste0(glued_id[!str_detect(glued_id, fixed(x$num_inv_canonical))], collapse = ", ")
    
    cat(x$description, "\n\n")
    
    
    meta <- tibble::tibble(
      Field = c(
        "Dimensions",
        "Material",
        "Category",
        "Polychromy",
        "Tool marks",
        "Inscription",
        "Provenance",
        "Bibliography"
      ),
      Value = c(
        x$dimensions_pub,
        x$material_original,
        x$category_original,
        x$polychromy_original,
        x$tool_marks,
          if_else(is.na(x$inscription), NA,  
                  paste0(x$inscription,
                         " (depth of hieroglyphs: ", x$inscription_depth, " cm)", 
          collapse = "")
          ),
        x$provenance,
        x$bibliography
      )
    )
    
    print(
      knitr::kable(
        meta %>%
          drop_na(Value),
        format = "simple",
        padding = 2,
        align = c("l","l"),
        col.names = c("","")
      )
    )
    
    
    
    cat("\n\n")
  }




fragments %>%
  filter(record_id %in% unlist(selected_ids)) %>%
  select(num_inv_canonical) %>%
  unlist() %>%
  paste0(collapse = "; ")





fragments %>%
  filter(record_id == "F0010") %>%
  select(statue_assignment_raw) 








tibble(
  x = c(5, 15, 25),
  size = if_else(x > 10, "Large", "Small")
)



fragments %>%
  filter(included != "yes" | !is.na(included)) %>%
  select(included)


if(
fragments %>%
#  filter(str_detect(included, "no", negate = TRUE)) %>%
  select(included) %>%
  distinct() %>%
  drop_na() %>%
  pull() %>%
  length() == 1) {
 
  print("hello")
  
} else {
  
  cat(
    "### Further fragments associated:"
  )
  
  cat("\n\n")
  
  
  cat(
    fragments %>%
      filter(record_id %in% unlist(selected_ids) & included == "no") %>%
      select(num_inv_canonical) %>%
      arrange(str_rank(num_inv_canonical, numeric = TRUE)) |>
      unlist() %>%
      paste0(collapse = "; "),
    "\n\n",
    sep = ""
  ) 

}

  






if(
  fragments %>%
  #  filter(str_detect(included, "no", negate = TRUE)) %>%
  filter(grepl(statue_assignment_raw_sep, prob_statue_assignment)) %>%
  # #select(included) %>%
  # distinct() %>%
  # drop_na() %>%
  # pull() %>%
  nrow() == 0) {
  
  print("hello")
  
} else {
  
  cat(
    "### Probably associated fragments:"
  )
  
  cat("\n\n")
  
  
  cat(
    fragments %>%
      #filter(record_id %in% unlist(selected_ids) & included == "no") %>%
      filter(grepl(statue_assignment_raw_sep, prob_statue_assignment)) %>%
      select(num_inv_canonical) %>%
      arrange(str_rank(num_inv_canonical, numeric = TRUE)) |>
      unlist() %>%
      paste0(collapse = "; "),
    "\n\n",
    sep = ""
  ) 
  
}



fragments %>%
  filter(record_id %in% unlist(selected_ids) & included == "no") %>%
  select(dim_1_cm,dim_2_cm, dim_3_cm) %>%
  ggplot(aes(x = dim_1_cm , y = dim_2_cm, z = dim_3_cm)) +
  geom_point_3d(
    size = 3,
    color = "black",
    ref_lines = TRUE,
    ref_faces = c("ymax", "xmax")
  ) +
  coord_3d()
  




statues |>
  filter(
    !is.na(drawing_file),
    drawing_file != "" &
      statue_id == statue_assignment_raw_sep
  ) |>
  pull(drawing_file) |>
  unique() |>
  first()




if_else(is.na(x$inscription) & is.na(x$inscription_depth), NA,
        
        if_else(str_starts(x$inscription, fixed("$")),
                paste0("depth of ", str_split_i(x$inscription, fixed("$"), 2), ": ", x$inscription_depth, " cm"),
                
                paste0(
                  paste0("*", x$inscription, "*"), 
                  " (depth of hieroglyphics: ", x$inscription_depth, " cm)",
                  collapse = "")
        )
)




   

fragments %>%
  filter(review_status == "unreviewed" & inscription == "Ra [ - ]") %>%
  select(num_inv_canonical)

inventaire_shuk %>%
  filter(num_inv %in% 
           unlist(
             fragments %>%
               filter(review_status == "unreviewed" & inscription == "Ra [ - ]") %>%
               select(num_inv_canonical)
           )) %>% 
  select(num_inv, inscription) %>%
  writexl::write_xlsx("inv-num.xlsx")









fragment_boxes <-
  fragments %>%
  select(template_Nov2026) %>%
  drop_na() %>%
  mutate(across(where(is.character), tolower)) %>%
  distinct() %>%
  arrange(str_rank(template_Nov2026, numeric = FALSE)) %>%
  pull()



fragment_boxes

i <- 11





for (i in c(2:5)) {
  
 cat(
    
    "**",
    fragments %>%
      filter(tolower(template_Nov2026) ==  fragment_boxes[i]) %>%
      select(statue_assignment_raw, template_Nov2026) %>%
      
      mutate(
        # 1. Extract the part before "_" (e.g., "StatueA" or "statueD")
        search_term = str_extract(template_Nov2026, paste0("^[^", "_", "]+"))
        ) %>%
      
      mutate( 
        # 2. Capture everything after "statue" (e.g., "A" or "D/E")
        raw_letters = str_match(search_term, regex("^statue\\s*([a-z0-9/]+)", ignore_case = TRUE))[, 2],
        
        # 3. Format each letter as "Statue X", verify it is in var1, and rejoin with " / "
        matched_var1 = if_else(
          # Only take TRUE path if raw_letters actually matched a "Statue X" pattern
          !is.na(raw_letters),
          
          coalesce(str_detect(search_term, regex("statue", ignore_case = TRUE)), FALSE),
          
          # TRUE Path
          map2_chr(raw_letters, statue_assignment_raw, ~ {
          if (is.na(.x) || is.na(.y)) return(NA_character_)
          
          # Split "D/E" -> c("D", "E") -> c("Statue D", "Statue E")
          letters_vec <- str_split(.x, "/")[[1]] %>% str_trim() %>% str_to_upper()
          candidates  <- paste("Statue", letters_vec)
          
          # Keep only candidates that actually exist in var1
          valid <- candidates[str_detect(.y, regex(paste0("\\b", candidates, "\\b"), ignore_case = TRUE))]
          
          if (length(valid) > 0) paste(valid, collapse = " / ") else NA_character_
        }),
        
        
        # FALSE Path
        str_to_sentence(str_replace_all(search_term, "-", " "))
        
        )
      ) %>%
      pull(matched_var1) %>%
      unique() %>%
    paste0(collapse = "; ")

  
    
      
      # 1. Extract everything in col1 before the stop character
      mutate(search_term = str_extract(template_Nov2026, paste0("^[^", "_", "]+"))) %>%
      filter(!is.na("_"), str_trim("_") != "") %>%
      
      # 2. Match search_term against space-stripped items in var1
      mutate(
        matched_var1 = map2_chr(statue_assignment_raw, "_", ~ {
          # 1. Guard against missing values in var1 or search_term
          if (is.na(.x) || is.na(.y) || .y == "") return(NA_character_)
          
          # 2. Split var1 by "/" and trim spaces
          options <- str_trim(str_split(.x, "/")[[1]])
          
          # 3. Normalize BOTH strings: lowercase + remove non-alphanumeric chars (spaces, hyphens, etc.)
          options_clean <- str_to_lower(str_remove_all(options, "[^a-zA-Z0-9]"))
          term_clean    <- str_to_lower(str_remove_all(.y, "[^a-zA-Z0-9]"))
          
          # 4. Match (use == for exact normalized match, or str_detect for partial match)
          match_val <- options[options_clean == term_clean]
          
          # Fallback: if exact match fails, check if term is contained inside an option
          if (length(match_val) == 0) {
            match_val <- options[str_detect(options_clean, fixed(term_clean))]
          }
          
          if (length(match_val) > 0) match_val[1] else NA_character_
        })
      )
    
    %>%
      
      # 3. Search for that term in either col1 or col2
      filter(
        str_detect(statue_assignment_raw, fixed("_")) | 
          str_detect(template_Nov2026, fixed("_"))
      )
    
    
    
    
      paste0(collapse = "; "),
    "**\n\n",
    
    "**",
    fragments %>%
      filter(tolower(template_Nov2026) ==  fragment_boxes[i]) %>%
      select(num_inv_canonical) %>%
      arrange(str_rank(num_inv_canonical, numeric = TRUE)) %>%
      unlist() %>%
      paste0(collapse = "; "),
    "**\n\n",
    
    "**",
    fragments %>%
      filter(tolower(template_Nov2026) ==  fragment_boxes[i]) %>%
      select(scanned) %>%
      mutate(
      result = dplyr::if_else(
        str_detect(scanned, "yes"),
        "Scanned",
        "Not Scanned",
        missing = "Not Scanned")
      ) %>%
      distinct(result) %>%
      paste0(collapse = "; "),
    "**\n\n",
    
    "**Box-Nr.: ",
    fragments %>%
      filter(tolower(template_Nov2026) ==  fragment_boxes[i]) %>%
      select(template_Nov2026) %>%
      first() %>%
      str_extract("(?<=_box).*") %>%
      paste0(collapse = "; "),
    "**\n\n",
    
    sep = ""
  )
  
}



# Sample tibble
df <- tibble(text_col = c("apple_pie", "banana_bread", "apple_juice"))


df %>%
  mutate(result = if_else(str_detect(text_col, "apple"), "Contains Apple", "Other"))











p <- fragments %>%
  filter(review_status %in% c(
    "check number",
    "unreviewed"
  )
  ) %>%
ggplot(
  aes(
    x = review_status,
    text = paste0(
      num_inv_canonical
    ),
    fill = num_inv_canonical
    )
) +
  geom_bar() +
  labs(
    title = "Fragments missing / with double number",
    x = "Review status",
    y = "Count"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none"
    )


ggplotly(p, tooltip = "text")





library(dplyr)
library(tidyr)
library(stringr)

# Step 1: Parse everything
parsed <- fragments %>%
  mutate(
    prefix = str_extract(num_inv_canonical, "^[A-Za-z]+-?"),
    parts = str_split(str_remove(num_inv_canonical, "^[A-Za-z]+-?"), "\\+")
  ) %>%
  unnest(parts) %>%
  mutate(
    parts = str_trim(parts),
    ends_with_single_q = str_detect(parts, "(?<!\\?)\\?$"),
    is_valid_present = !str_detect(parts, "\\?"),
    seq_num = if_else(
      is_valid_present | ends_with_single_q,
      as.integer(str_extract(parts, "^\\d+")),
      NA_integer_
    )
  ) %>%
  filter(!str_starts(prefix, "L-"))

# Step 2: Compute missing, "given with ?", and "double number"
missing_seq <- parsed %>%
  filter(!is.na(seq_num)) %>%
  group_by(prefix) %>%
  summarise(
    present = list(unique(seq_num[which(is_valid_present)])),
    uncertain = list(unique(seq_num[which(ends_with_single_q)])),
    min_val = min(seq_num),
    max_val = max(seq_num),
    .groups = "drop"
  ) %>%
  rowwise() %>%
  mutate(
    double_nums = list(intersect(present, uncertain)),
    true_missing_nums = list(setdiff(min_val:max_val, present)),
    all_target_nums = list(sort(unique(c(true_missing_nums, double_nums)))),
    category = list(case_when(
      all_target_nums %in% double_nums ~ "double number",
      all_target_nums %in% uncertain   ~ "given with ?",
      TRUE                             ~ "missing"
    )),
    missing_labels = list(paste0(prefix, all_target_nums))
  ) %>%
  select(prefix, min_val, max_val, missing_labels, category) %>%
  unnest(c(missing_labels, category)) %>%
  # Join back to fragments so "given with ?" and "double number" rows recover all their metadata
  left_join(
    fragments %>% mutate(match_key = str_remove(num_inv_canonical, "\\?$")),
    by = c("missing_labels" = "match_key")
  )

# Step 3: Keep strings containing '???' intact WITH all original columns
triple_q_rows <- fragments %>%
  filter(str_detect(num_inv_canonical, "\\?{3}")) %>%
  mutate(
    prefix = str_extract(num_inv_canonical, "^[A-Za-z]+-?"),
    missing_labels = num_inv_canonical,
    category = "kept intact (???)"
  ) %>%
  filter(!str_starts(prefix, "L-"))

# Step 4: Extract review_status rows WITH all original columns
review_rows <- fragments %>%
  filter(!is.na(review_status)) %>%
  mutate(
    prefix = str_extract(num_inv_canonical, "^[A-Za-z]+-?"),
    missing_labels = num_inv_canonical,
    category = as.character(review_status)
  ) %>%
  filter(!str_starts(prefix, "L-"))

# Step 5: Stack everything together (all columns from fragments are preserved!)
final_output <- bind_rows(
  missing_seq,
  triple_q_rows,
  review_rows
) %>%
  # Optional: put key summary columns first, followed by all original columns
  select(prefix, missing_labels, category, min_val, max_val, everything())

View(final_output)



text_label_graph <- function(data) {
  paste0(
    "<b>Inventory no.:</b> ", data$num_inv_canonical, "<br>",
    "<b>Dimensions:</b> ", paste0(
      format(as.numeric(data$dim_1_cm), digits = 3, format = "f"), " × ",
      format(as.numeric(data$dim_2_cm), digits = 3, format = "f"), " × ",
      format(as.numeric(data$dim_3_cm), digits = 3, format = "f"), " cm"
    ), "<br>",
    "<b>Material:</b> ", data$material_original, "<br>",
    "<b>Category:</b> ", data$category_level2, "<br>",
    "<b>Polychromy:</b> ", data$polychromy_original, "<br>",
    "<b>Tool marks:</b> ", data$tool_marks, "<br>",
    "<b>Inscription:</b> ", data$inscription, "<br>",
    "<b>Provenance:</b> ", data$provenance, "<br>",
    "<b>Notes:</b> ", data$research_notes, "<br>",
    "<b>Bibliography:</b> ", data$bibliography_short, "<br>"
  )
}



p <- final_output %>%
  filter(category %in% c("missing", "double number", "kept intact (???)", "unreviewed")) %>%
  ggplot(
    aes(
      x = category,
      text = paste0(
        "<b>Inventory no.:</b> ", num_inv_canonical, "<br>",
        "<b>Dimensions:</b> ", paste0(
          format(as.numeric(dim_1_cm), digits = 3, format = "f"), " × ",
          format(as.numeric(dim_2_cm), digits = 3, format = "f"), " × ",
          format(as.numeric(dim_3_cm), digits = 3, format = "f"), " cm"
        ), "<br>",
        "<b>Material:</b> ", material_original, "<br>",
        "<b>Category:</b> ", category_level2, "<br>",
        "<b>Polychromy:</b> ", polychromy_original, "<br>",
        "<b>Tool marks:</b> ", tool_marks, "<br>",
        "<b>Inscription:</b> ", inscription, "<br>",
        "<b>Provenance:</b> ", provenance, "<br>",
        "<b>Notes:</b> ", research_notes, "<br>",
        "<b>Bibliography:</b> ", bibliography_short, "<br>"
      ),
      fill = factor(num_inv_canonical) # Ensures discrete stacking
    )
  ) +
  geom_bar() +
  labs(
    x = "Review status",
    y = "Count"
  ) +
  geom_text(
    stat = "count",                          # Collapses rows to 1 label per segment
    aes(label = factor(num_inv_canonical)),                       # Grabs the num_inv_canonical value
    position = position_stack(vjust = 0.5),  # Centers text inside the bar segment
    color = "white",
    fontface = "bold"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none"
  )


ggplotly(p, tooltip = "text")











source("R/setup.R")
source("R/catalogue_helpers.R")

current_statue <- statue_assignment_raw_sep

statue_data <- build_statue_catalogue(
  fragments = fragments,
  statue_id = current_statue
)

selected_ids <- statue_data$selected_ids
catalogue <- statue_data$catalogue
further_fragments <- statue_data$further_fragments
probable_fragments <- statue_data$probable_fragments

statue_record <- statues |>
  dplyr::filter(statue_id == current_statue) |>
  dplyr::slice_head(n = 1)

if (nrow(statue_record) == 0) {
  stop("No entry found in the statues sheet for: ", current_statue)
}






checked_n <- catalogue |>
  dplyr::filter(
    !review_status %in% c("unreviewed", "to check")
  ) |>
  nrow()

scanned_n <- catalogue |>
  dplyr::filter(
    stringr::str_detect(
      dplyr::coalesce(scanned, ""),
      stringr::fixed("yes")
    )
  ) |>
  nrow()

description_text <- statue_record$statue_description[[1]]

cat(
  "Fragments linked to this reconstruction: **",
  nrow(catalogue),
  "**.\n\n",
  description_text,
  ".\n\n",
  
  "Checked: **",
  checked_n,
  "**.\n\n",
  
  "Scanned: **",
  scanned_n,
  "**.\n\n",
  
  "Box(es): **",
  NA,
  ".**\n\n",
  
  sep = ""
)


paste0(
  catalogue %>% 
    select(template_Nov2026) %>%
    distinct() %>%
    dplyr::arrange(
      stringr::str_rank(template_Nov2026, numeric = TRUE)
    ) %>%
    dplyr::pull(template_Nov2026),
  collapse = "; "
)












# Clean text casing/spaces so names match reliably
coords_df <- locations |> mutate(location_clean = trimws(tolower(location)))
data_df   <- fragments   |> 
  mutate(location_clean = trimws(tolower(location))) %>%
  add_count(location_clean, name = "location_count")
 
# Merge coordinates onto your data
map_data <- data_df |>
  left_join(coords_df, by = "location_clean") |>
  # Remove rows missing coordinates so Leaflet doesn't throw warnings
  filter(!is.na(coordiate_lat) & !is.na(coordiate_long))

leaflet(data = map_data) |>
  addTiles() |>
  addMarkers(
    lng = ~coordiate_long,
    lat = ~coordiate_lat,
    popup = ~paste0(
      "<b>Location:</b> ", location.x, "<br>",
      "<b>No. of fragments:</b> ", location_count
    )
  )





