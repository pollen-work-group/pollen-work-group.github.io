
# ============================================================
# Automatically retrieve pollen-related publications
# Pollen Working Group
# Using ORCID identifiers and OpenAlex API
# ============================================================

library(httr2)
library(dplyr)
library(readr)
library(purrr)
library(stringr)

# ============================================================
# 1. User settings
# ============================================================

start_year <- 2024

member_file <- "data/members.csv"
output_file <- "data/publications.csv"

# Load API key from .Renviron if necessary
if (!nzchar(Sys.getenv("OPENALEX_API_KEY"))) {
  
  env_file <- path.expand("~/.Renviron")
  
  if (file.exists(env_file)) {
    readRenviron(env_file)
  }
}

api_key <- Sys.getenv("OPENALEX_API_KEY")

if (!nzchar(api_key)) {
  stop("Please configure OPENALEX_API_KEY in .Renviron.")
}

cat("OpenAlex API key successfully loaded.\n")

# Keywords for pollen-related publications

pollen_keywords <- c(
  "pollen",
  "aerobiology",
  "aeroallergen",
  "pollinosis",
  "airborne allergen",
  "airborne biological particles",
  "bioaerosol",
  "hay fever"
)

keyword_pattern <- paste(
  pollen_keywords,
  collapse = "|"
)

# ============================================================
# 2. Read member information
# ============================================================

members <- read_csv(
  member_file,
  show_col_types = FALSE,
  col_types = cols(.default = col_character())
)

# Check required columns

required_columns <- c("Name", "ORCID")

if (!all(required_columns %in% names(members))) {
  stop("members.csv must contain Name and ORCID columns.")
}

# Standardize ORCID format

members <- members %>%
  mutate(
    ORCID = trimws(ORCID),
    ORCID = sub(
      "^https?://(www\\.)?orcid\\.org/",
      "",
      ORCID,
      ignore.case = TRUE
    ),
    ORCID = sub("/$", "", ORCID),
    ORCID = toupper(ORCID),
    ORCID = na_if(ORCID, "")
  )

# Identify members with missing or invalid ORCID

orcid_pattern <- 
  "^[0-9]{4}-[0-9]{4}-[0-9]{4}-[0-9]{3}[0-9X]$"

invalid_members <- members %>%
  filter(
    is.na(ORCID) |
      !grepl(orcid_pattern, ORCID)
  )

if (nrow(invalid_members) > 0) {
  
  cat("\nMembers skipped due to missing or invalid ORCID:\n")
  
  print(
    invalid_members %>%
      select(Name, ORCID)
  )
}

# Retain members with valid ORCID format

members <- members %>%
  filter(
    !is.na(ORCID),
    grepl(orcid_pattern, ORCID)
  ) %>%
  distinct(Name, ORCID, .keep_all = TRUE)

if (nrow(members) == 0) {
  stop("No members with valid ORCID identifiers were found.")
}

cat(
  "\nNumber of members to search:",
  nrow(members),
  "\n"
)

# ============================================================
# 3. Helper functions
# ============================================================

# Handle missing values returned by OpenAlex

get_value <- function(x, default = NA_character_) {
  
  if (is.null(x) || length(x) == 0) {
    return(default)
  }
  
  return(x)
}

# Create an empty publication table

empty_publications <- function() {
  
  tibble(
    OpenAlex_ID = character(),
    Title = character(),
    Authors = character(),
    Journal = character(),
    Year = integer(),
    Date = character(),
    DOI = character(),
    Abstract = character(),
    Member = character()
  )
}

# Reconstruct abstract from OpenAlex inverted index

get_abstract <- function(index) {
  
  if (is.null(index) || length(index) == 0) {
    return("")
  }
  
  positions <- unlist(
    index,
    use.names = FALSE
  )
  
  words <- rep(
    names(index),
    lengths(index)
  )
  
  paste(
    words[order(positions)],
    collapse = " "
  )
}

# ============================================================
# 4. Retrieve publications for one member using ORCID
# ============================================================

get_publications <- function(orcid, member_name) {
  
  cat("\n----------------------------------------\n")
  cat("Retrieving publications for:", member_name, "\n")
  cat("ORCID:", orcid, "\n")
  cat("----------------------------------------\n")
  
  cursor <- "*"
  all_works <- list()
  
  repeat {
    
    response <- request(
      "https://api.openalex.org/works"
    ) %>%
      req_url_query(
        api_key = api_key,
        filter = paste0(
          "author.orcid:", orcid,
          ",from_publication_date:",
          start_year, "-01-01",
          ",type:article|review"
        ),
        sort = "publication_date:desc",
        per_page = 100,
        cursor = cursor
      ) %>%
      req_retry(max_tries = 5) %>%
      req_timeout(60) %>%
      req_perform()
    
    result <- resp_body_json(
      response,
      simplifyVector = FALSE
    )
    
    if (length(result$results) == 0) {
      break
    }
    
    all_works <- c(
      all_works,
      result$results
    )
    
    cursor <- result$meta$next_cursor
    
    if (is.null(cursor) || !nzchar(cursor)) {
      break
    }
    
    Sys.sleep(0.3)
  }
  
  cat(
    "Total publications retrieved:",
    length(all_works),
    "\n"
  )
  
  # Handle members with no publications
  
  if (length(all_works) == 0) {
    
    cat("No publications found for this ORCID.\n")
    
    return(empty_publications())
  }
  
  # ==========================================================
  # Extract publication information
  # ==========================================================
  
  papers <- map_dfr(all_works, function(work) {
    
    author_names <- map_chr(
      work$authorships,
      function(a) {
        get_value(a$author$display_name, "")
      }
    )
    
    abstract <- get_abstract(
      work$abstract_inverted_index
    )
    
    tibble(
      OpenAlex_ID = get_value(work$id),
      
      Title = get_value(work$title, ""),
      
      Authors = paste(
        author_names,
        collapse = ", "
      ),
      
      Journal = get_value(
        work$primary_location$source$display_name
      ),
      
      Year = as.integer(
        get_value(
          work$publication_year,
          NA_integer_
        )
      ),
      
      Date = get_value(
        work$publication_date
      ),
      
      DOI = get_value(work$doi),
      
      Abstract = abstract,
      
      Member = member_name
    )
  })
  
  # ==========================================================
  # Retain pollen-related publications
  # ==========================================================
  
  papers <- papers %>%
    filter(
      str_detect(
        paste(Title, Abstract),
        regex(
          keyword_pattern,
          ignore_case = TRUE
        )
      )
    )
  
  cat(
    "Pollen-related publications:",
    nrow(papers),
    "\n"
  )
  
  return(papers)
}

# ============================================================
# 5. Retrieve publications for all members
# ============================================================

publications <- map2_dfr(
  members$ORCID,
  members$Name,
  get_publications
)

# Handle cases where no publications are returned

if (nrow(publications) == 0) {
  
  publications <- empty_publications()
  
  warning("No pollen-related publications were found.")
}

# ============================================================
# 6. Remove duplicate publications
# ============================================================

publications <- publications %>%
  mutate(
    DOI = na_if(trimws(DOI), ""),
    
    Publication_ID = if_else(
      !is.na(DOI),
      tolower(DOI),
      OpenAlex_ID
    )
  ) %>%
  group_by(Publication_ID) %>%
  mutate(
    Member = paste(
      sort(unique(Member)),
      collapse = "; "
    )
  ) %>%
  slice_head(n = 1) %>%
  ungroup() %>%
  arrange(desc(Date))

# ============================================================
# 7. Select output variables
# ============================================================

publications <- publications %>%
  select(
    Year,
    Date,
    Title,
    Authors,
    Journal,
    DOI,
    Member,
    OpenAlex_ID
  )

# ============================================================
# 8. Save CSV
# ============================================================

dir.create(
  dirname(output_file),
  recursive = TRUE,
  showWarnings = FALSE
)

write_csv(
  publications,
  output_file,
  na = ""
)

# ============================================================
# 9. Summary of retrieved publications
# ============================================================

cat("\n====================================\n")
cat("Publication retrieval completed.\n")
cat("Members searched:", nrow(members), "\n")
cat("Members skipped:", nrow(invalid_members), "\n")
cat("Total unique publications:", nrow(publications), "\n")
cat("Output:", output_file, "\n")
cat("====================================\n")

if (nrow(publications) > 0) {
  
  cat("\nNumber of publications by year:\n")
  
  print(
    publications %>%
      count(Year, name = "Publications") %>%
      arrange(desc(Year))
  )
  
  cat("\nNumber of publications by member:\n")
  
  print(
    publications %>%
      tidyr::separate_rows(Member, sep = "; ") %>%
      count(Member, name = "Publications") %>%
      arrange(desc(Publications))
  )
  
  cat("\nRetrieved publication titles:\n")
  
  print(
    publications %>%
      select(Year, Title, Member),
    n = Inf
  )
}
