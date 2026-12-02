library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(readr)
library(purrr)
library(ggplot2)
library(kableExtra)
library(officer)
library(plotly)
library(lubridate)
library(DT)

source("R/load_data.R")
source("R/helpers.R")

db <- load_radjedef_data()

fragments <- db$fragments
statues <- db$statues