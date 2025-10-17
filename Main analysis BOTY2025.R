pacman::p_load(tidyverse, httr2, rvest, stringi, curl, readxl, patchwork)

sharepoint_url <- "https://forestandbird.sharepoint.com/:x:/s/ExternalDocumentHosting/EQ6WroNxzuNHtp84_v05FAcBeX7m5kItLFyI8tctPdyFKw?rtime=ALNLkLkN3kg&download=1"
tmp <- tempfile(fileext = ".xlsx")
curl_download(sharepoint_url, tmp)

# sanity check: .xlsx is a ZIP and should start with "PK"
raw <- readBin(tmp, what = "raw", n = 4)
stopifnot(rawToChar(raw) == "PK\003\004")  # if this fails, you didn't get a real xlsx

# Initial data from 2025 bird of the year
birds <- read_excel(tmp, sheet = 1)

# Clean Candidate names and create webpage URLs
birds <- birds |>
  # Remove all macrons and set to lowercase
  mutate(
    Candidate = Candidate |>
      stri_trans_general("Latin-ASCII") |>  # removes macrons and accents
      tolower()                             # convert to lowercase
  ) |>
  # Rename some birds to get the appropriate webpage
  mutate(
    Candidate = case_when(
      Candidate == "ruru"                          ~ "morepork",
      Candidate == "fantail"                       ~ "new-zealand-fantail",
      Candidate == "takahe"                        ~ "south-island-takahe",
      Candidate == "hihi"                          ~ "stitchbird",
      Candidate == "hoiho"                         ~ "yellow-eyed-penguin",
      Candidate == "toroa"                         ~ "antipodean-albatross",
      Candidate == "kokako"                        ~ "north-island-kokako",
      Candidate == "whio"                          ~ "blue-duck",
      Candidate == "Kōkako"                        ~ "North Island kokako",
      Candidate == "kiwi pukupuku"                 ~ "little-spotted-kiwi-kiwi-pukupuku",
      Candidate == "korora"                        ~ "little-penguin",
      Candidate == "kereru"                        ~ "new-zealand-pigeon",
      Candidate == "kotare"                        ~ "sacred-kingfisher",
      Candidate == "southern new zealand dotterel" ~ "new-zealand-dotterel",
      Candidate == "northern new zealand dotterel" ~ "new-zealand-dotterel",
      Candidate == "koka"                          ~ "south-island-kokako",
      Candidate == "saddleback"                    ~ "north-island-saddleback",
      Candidate == "kaki"                          ~ "black-stilt",
      Candidate == "miromiro"                      ~ "tomtit",
      Candidate == "tauhou"                        ~ "silvereye",
      Candidate == "new zealand robin"             ~ "north-island-robin",
      Candidate == "korimako"                      ~ "bellbird",
      Candidate == "tawaki"                        ~ "fiordland-crested-penguin",
      Candidate == "harrier"                       ~ "swamp-harrier",
      Candidate == "puteketeke"                    ~ "australasian-crested-grebe",
      Candidate == "mohua"                         ~ "yellowhead",
      Candidate == "putangitangi"                  ~ "paradise-shelduck",
      Candidate == "pipit"                         ~ "new-zealand-pipit",
      Candidate == "scaup"                         ~ "new-zealand-scaup",
      Candidate == "red knot"                      ~ "lesser-knot",
      Candidate == "cook's petrel"                 ~ "cooks-petrel",
      Candidate == "hutton's shearwater"           ~ "huttons-shearwater",
      .default                                     = Candidate
    )
  ) |>
  # Create an attribute with best first estimates of webpages
  mutate(webpage = str_c(
    "https://www.nzbirdsonline.org.nz/species/",
    gsub(" ", "-", Candidate)
  ))

## 2) Scraper helpers -------------------------------------------------------

# Pull the text that follows a given label (e.g., "Order:", "Family:", etc.)
extract_field <- function(html, label) {
  # Look for a div whose *exact text* is the label with a trailing colon, then take the next sibling's text
  xp <- sprintf("//div[normalize-space(text())='%s:']/following-sibling::div[1]", label)
  node <- html_element(html, xpath = xp)
  if (is.na(node)) return(NA_character_)
  str_squish(html_text2(node))
}

# Scrape four fields from one NZ Birds Online species page
scrape_nzbo <- function(url, timeout_sec = 12) {
  req <- request(url) |>
    req_user_agent("Mozilla/5.0 (NZ birds scraper; contact: you@example.com)") |>
    req_timeout(timeout_sec)
  
  resp <- tryCatch(req_perform(req), error = function(e) NULL)
  if (is.null(resp)) {
    return(tibble(
      Order = NA_character_, Family = NA_character_,
      `New Zealand status` = NA_character_, `Conservation status` = NA_character_
    ))
  }
  
  html <- read_html(resp_body_string(resp))
  
  tibble(
    Order                 = extract_field(html, "Order"),
    Family                = extract_field(html, "Family"),
    `New Zealand status`  = extract_field(html, "New Zealand status"),
    `Conservation status` = extract_field(html, "Conservation status")
  )
}

## 3) Apply to all rows (polite rate limit) ---------------------------------
scrape_one <- function(u) {
  Sys.sleep(0.25)                  # be polite to the site
  tryCatch(scrape_nzbo(u), error = function(e)
    tibble(
      Order = NA_character_, Family = NA_character_,
      `New Zealand status` = NA_character_, `Conservation status` = NA_character_
    )
  )
}

attrs <- purrr::map(birds$webpage, scrape_one) |> list_rbind()

birds_enriched <- bind_cols(birds, attrs)

# Create summaries
birds_enriched_NZ_status <- birds_enriched |>
  group_by(`New Zealand status`) |>
  summarise(
    n = n(),
    Total_Votes = sum(Votes),
    Average_Votes = Total_Votes/n,
    .groups = "drop"
  ) |>
  arrange(desc(Total_Votes))

birds_enriched_Conservation_status <- birds_enriched |>
  group_by(`Conservation status`) |>
  summarise(
    n = n(),
    Total_Votes = sum(Votes),
    Average_Votes = Total_Votes/n,
    .groups = "drop"
  ) |>
  arrange(desc(Total_Votes))

birds_enriched_order <- birds_enriched |>
  group_by(Order) |>
  summarise(
    n = n(),
    Total_Votes = sum(Votes),
    Average_Votes = Total_Votes/n,
    .groups = "drop"
  ) |>
  arrange(desc(Total_Votes))

birds_enriched_family <- birds_enriched |>
  group_by(Family) |>
  summarise(
    n = n(),
    Total_Votes = sum(Votes),
    Average_Votes = Total_Votes/n,
    .groups = "drop"
  ) |>
  arrange(desc(Total_Votes))

# Create graphics for total votes by each attribute
p1 <- birds_enriched_NZ_status |> 
  ggplot(aes(x = reorder(`New Zealand status`, -Total_Votes), y = Total_Votes, fill = `New Zealand status`)) +
  geom_col() +
  labs(
    title = "2025 NZ Bird of the Year Votes by New Zealand Status",
    x = "New Zealand Status",
    y = "Total Votes"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
  )

p2 <- birds_enriched_Conservation_status |> 
  ggplot(aes(x = reorder(`Conservation status`, -Total_Votes), y = Total_Votes, fill = `Conservation status`)) +
  geom_col() +
  labs(
    title = "2025 NZ Bird of the Year Votes by Conservation Status",
    x = "Conservation Status",
    y = "Total Votes"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
  )

p3 <- birds_enriched_order |> 
  ggplot(aes(x = reorder(Order, -Total_Votes), y = Total_Votes, fill = Order)) +
  geom_col() +
  labs(
    title = "2025 NZ Bird of the Year Votes by Order",
    x = "Order",
    y = "Total Votes"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
  )

p4 <- birds_enriched_family |> 
  ggplot(aes(x = reorder(Family, -Total_Votes), y = Total_Votes, fill = Family)) +
  geom_col() +
  labs(
    title = "2025 NZ Bird of the Year Votes by Family",
    x = "Family",
    y = "Total Votes"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
  )

# Combine plots
combined_plot <- ((p1 | p2) / (p3 | p4)) +
  plot_annotation(
    title = "2025 New Zealand Bird of the Year Votes Analysis",
    subtitle = "Votes grouped by New Zealand Status, Conservation Status, Order, and Family",
    caption = "Data Source: NZ Birds Online & Bird of the Year 2025"
  )

# Create graphics for average votes by each attribute
p5 <- birds_enriched_NZ_status |> 
  ggplot(aes(x = reorder(`New Zealand status`, -Average_Votes), y = Average_Votes, fill = `New Zealand status`)) +
  geom_col() +
  labs(
    title = "2025 NZ Bird of the Year Average Votes by New Zealand Status",
    x = "New Zealand Status",
    y = "Average Votes"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
  )

p6 <- birds_enriched_Conservation_status |> 
  ggplot(aes(x = reorder(`Conservation status`, -Average_Votes), y = Average_Votes, fill = `Conservation status`)) +
  geom_col() +
  labs(
    title = "2025 NZ Bird of the Year Average Votes by Conservation Status",
    x = "Conservation Status",
    y = "Average Votes"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
  )

p7 <- birds_enriched_order |> 
  ggplot(aes(x = reorder(Order, -Average_Votes), y = Average_Votes, fill = Order)) +
  geom_col() +
  labs(
    title = "2025 NZ Bird of the Year Average Votes by Order",
    x = "Order",
    y = "Average Votes"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
  )

p8 <- birds_enriched_family |> 
  ggplot(aes(x = reorder(Family, -Average_Votes), y = Average_Votes, fill = Family)) +
  geom_col() +
  labs(
    title = "2025 NZ Bird of the Year Average Votes by Family",
    x = "Family",
    y = "Average Votes"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
  )

# Combine plots
combined_avg_plot <- ((p5 | p6) / (p7 | p8)) +
  plot_annotation(
    title = "2025 New Zealand Bird of the Year Average Votes Analysis",
    subtitle = "Average Votes grouped by New Zealand Status, Conservation Status, Order, and Family",
    caption = "Data Source: NZ Birds Online & Bird of the Year 2025"
  )

# Get birds with the highest votes in each grouping
(
  top_birds_NZ_status <- birds_enriched |>
    group_by(`New Zealand status`) |>
    slice_max(
      order_by = Votes,
      n = 1,
      with_ties = FALSE
    ) |>
    ungroup() |>
    select(`New Zealand status`, Candidate, Votes) |>
    arrange(Votes)
)

(
  top_birds_Conservation_status <- birds_enriched |>
    group_by(`Conservation status`) |>
    slice_max(
      order_by = Votes,
      n = 1,
      with_ties = FALSE
    ) |>
    ungroup() |>
    select(`Conservation status`, Candidate, Votes) |>
    arrange(Votes)
)

(
  top_birds_order <- birds_enriched |>
    group_by(Order) |>
    slice_max(
      order_by = Votes,
      n = 1,
      with_ties = FALSE
    ) |>
    ungroup() |>
    select(Order, Candidate, Votes) |>
    arrange(Votes)
)

(
  top_birds_family <- birds_enriched |>
    group_by(Family) |>
    slice_max(
      order_by = Votes,
      n = 1,
      with_ties = FALSE
    ) |>
    ungroup() |>
    select(Family, Candidate, Votes) |>
    arrange(Votes)
)
