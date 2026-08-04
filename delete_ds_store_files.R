library(tidyverse)

# get rid of all the .DS_Store files in the folders that we want to upload to figshare
list.files(pattern='\\.DS_Store', recursive=TRUE, all.files=TRUE) %>%
  as_tibble() %>%
  filter(
    !str_detect(value, '^\\.') |
    value=='.DS_Store'
  ) %>%
  pull(value) %>%
  file.remove()

