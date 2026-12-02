library(tidyverse)
library(dplyr)

source("r_scripts/lib/utils/datalake_root.r")

path <- file.path(
  dirname(normalizePath(get_datalake_root(), winslash = "/", mustWork = FALSE)),
  "Processed",
  "Title_classification",
  "current",
  "classification_export_current.csv"
)

df <- read.csv(path)

unique(df$topic)
df %>%
group_by(topic) %>%
summarise(count = n()) %>%
arrange(desc(count))

df %>%
filter(topic == "lifestyle") %>%
View()

review_dir <- file.path(dirname(dirname(path)), "review")
dir.create(review_dir, recursive = TRUE, showWarnings = FALSE)
write.csv(
  df %>% filter(topic == "lifestyle"),
  file = file.path(review_dir, "lifestyle_review_current.csv"),
  row.names = FALSE
)
