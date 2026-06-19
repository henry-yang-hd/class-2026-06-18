# Load required libraries
library(rvest)
library(tidyverse)

# Define the URL of the 2026 FIFA World Cup squads Wikipedia page
url <- "https://en.wikipedia.org/wiki/2026_FIFA_World_Cup_squads"

cat("Fetching webpage from Wikipedia...\n")
webpage <- read_html(url)

# Find heading and table nodes to process in document order
nodes <- html_nodes(webpage, "h2, h3, table.wikitable")

results <- list()
current_group <- NA_character_
current_country <- NA_character_

cat("Parsing team squad tables...\n")
for (i in seq_along(nodes)) {
  node <- nodes[[i]]
  tag <- html_name(node)
  
  if (tag == "h2") {
    # Clean the heading text
    text <- html_text(node) %>% 
      str_trim() %>% 
      str_remove_all("\\[edit\\]")
    
    # We only track groups (e.g., "Group A" through "Group L")
    if (str_detect(text, "^Group [A-L]$")) {
      current_group <- text
    } else {
      # Clear group when hitting non-group sections (e.g. Statistics, References)
      current_group <- NA_character_
    }
  } else if (tag == "h3") {
    # Update current country name
    current_country <- html_text(node) %>% 
      str_trim() %>% 
      str_remove_all("\\[edit\\]")
  } else if (tag == "table") {
    # Attempt to read the table
    df <- tryCatch(html_table(node), error = function(e) NULL)
    
    # Check if it has the standard squad table headers
    required_cols <- c("No.", "Pos.", "Player", "Date of birth (age)", "Club")
    if (!is.null(df) && all(required_cols %in% colnames(df))) {
      # Only process if we are within a valid group and team context
      if (!is.na(current_group) && !is.na(current_country)) {
        # Extract row elements to parse club flags
        rows <- html_nodes(node, "tr")
        # Exclude header rows with scope="col"
        data_rows <- rows[!map_lgl(rows, ~ length(html_nodes(.x, "th[scope='col']")) > 0)]
        # Exclude rows that don't have at least 7 cells
        data_rows <- data_rows[map_lgl(data_rows, ~ length(html_nodes(.x, "td, th")) >= 7)]
        
        # Extract club association from flag icon in the 7th column
        club_associations <- map_chr(data_rows, function(row) {
          cells <- html_nodes(row, "td, th")
          club_cell <- cells[7]
          flag_link <- html_node(club_cell, ".flagicon a")
          title <- html_attr(flag_link, "title")
          if (is.na(title) || is.null(title)) {
            flag_img <- html_node(club_cell, "span.flagicon img")
            title <- html_attr(flag_img, "alt")
          }
          return(as.character(title))
        })
        
        cleaned_df <- df %>%
          rename(
            number = `No.`,
            position = `Pos.`,
            player = `Player`,
            dob_age = `Date of birth (age)`,
            caps = `Caps`,
            goals = `Goals`,
            club = `Club`
          ) %>%
          mutate(
            group = current_group,
            country = current_country,
            # Clean position by removing the leading digit (sorting prefix like 1GK -> GK)
            position = str_remove(position, "^\\d+"),
            # Determine if player is captain from their name
            captain = str_detect(player, "(?i)captain"),
            # Clean player name by removing '(captain)' and whitespace
            player = str_trim(str_remove(player, "\\s*\\(captain\\)")),
            # Extract birthdate (YYYY-MM-DD format inside parenthesis)
            birthdate = as.Date(str_extract(dob_age, "[0-9]{4}-[0-9]{2}-[0-9]{2}")),
            # Extract age (digits following 'aged')
            age = as.integer(str_extract(dob_age, "(?<=aged\\s)\\d+")),
            # Ensure number, caps, and goals are parsed as integers
            number = as.integer(number),
            caps = as.integer(caps),
            goals = as.integer(goals),
            # Add the scraped club association
            club_association = club_associations
          ) %>%
          select(group, country, number, position, player, captain, birthdate, age, caps, goals, club, club_association)
        
        results[[length(results) + 1]] <- cleaned_df
      }
    }
  }
}

# Combine all parsed data frames
final_df <- bind_rows(results)

# Define output path
output_file <- "players.csv"

cat("Writing player squad data to", output_file, "...\n")
write_csv(final_df, output_file)

cat("Successfully parsed and saved data!\n")
cat(sprintf("Total players scraped: %d\n", nrow(final_df)))
cat(sprintf("Total countries parsed: %d\n", length(unique(final_df$country))))
