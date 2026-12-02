red_text <- function(text) {
  if (knitr::is_html_output()) {
    sprintf('<span style="color: red;">%s</span>', text)
  } else if (knitr::pandoc_to("docx")) {
    # Generates raw OpenXML via officer
    format(ftext(text, fp_text(color = "red")), type = "wml")
  } else {
    text
  }
}



