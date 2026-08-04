library(tidyverse)
library(osfr)

# osf_auth() not needed if authenticated from ~/.Renviron

infant_adult_smile_osf_project <- osf_retrieve_node('https://osf.io/E6t9b')

# get rid of all the .DS_Store files in the folders that we want to upload to osf)
list.files(pattern='\\.DS_Store', recursive=TRUE, all.files=TRUE) %>%
  as_tibble() %>%
  filter(
    !str_detect(value, '^\\.') |
    value=='.DS_Store'
  ) %>%
  pull(value) %>%
  file.remove()

# Upload the files in the root separately. They will all land in the osf project's root
root_files_to_upload_to_osf_tbl <- list.files(include.dirs=FALSE) %>%
  as_tibble() %>%
  filter(
    !str_detect(value, '\\.zsh$|\\.Rproj$') &
    !(value %in% list.dirs(recursive=FALSE, full.names=FALSE))
  )
osf_upload(
  infant_adult_smile_osf_project,
  root_files_to_upload_to_osf_tbl$value
)
# The files specified by folder will land in an appropriate folder in osf project
osf_upload(
  infant_adult_smile_osf_project,
  c('data', 'img', 'src'),
  recurse=TRUE,
  progress=TRUE
)

