library(tidyverse)
library(jsonlite)

#One file -> one row
process_file <- function(path) {                   #function for the "blank" path, path will be the file 
  df <- read_csv(path, show_col_types = FALSE)
  
  #keep only the JSON questionnaire responses in the datafile
  qrows <- df %>%
    filter(!is.na(response), str_starts(str_trim(response), "\\{")) #filter selects rows, the rows that satisfy the condition I've specified remain,the rest are removed
  #!is.na asks if the cell is empty, only the unempty ones are selected
  #str_trim deletes the spaces in the cell (if there are any)
  #str_start means extracting only the ones starting (\\) with {. bcoz the texts start with { in the data files. \\ means the following is a character
  
  #split each JSON into header/value pairs
  pairs <- map_dfr(qrows$response, function(x) {  # map_dfr = take each item from this list one by one, apply this operation, and paste the results one below the other
    parsed_json <- fromJSON(x)                               # fromJSON already knows how to split JSON into name/value pairs
    tibble(name = names(parsed_json), value = as.character(unlist(parsed_json)))  # tibble converts the splitted list from fromJSON into a two-column table
  })
  
  tibble(participant = df$participant[1], L1 = df$L1[1]) %>%       #[1] means "take the 1st value of that column." Since they are all the same in each participant's datafile, taking just one is sufficient
    bind_cols(pivot_wider(pairs, names_from = name, values_from = value)) #pivot_wider tilts the table sideways
  #bind_cols puts two tables side by side: participant information on the left and survey information on the right
}

#All files in a folder, one table
files <- list.files("folder", pattern = "\\.csv$", full.names = TRUE)

all_data <- map_dfr(files, process_file)

all_data <- all_data %>%
  mutate(age = as.numeric(age)) #makes the age column numeric, you can add other columns you want to analyse

all_data <- all_data %>%
  mutate(age_mean = mean(age, na.rm= TRUE)) #you can add other columns you want to analyse

write_csv(all_data, "participant_info.csv")
