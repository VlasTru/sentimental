library(rvest)
library(httr2)
library(purrr)
library(dplyr)
library(DBI)
library(duckdb)

# ---- Settings ---------------------------------------------------------------
base       <- "https://www.kommersant.ru"
user_agent <- "V. Trunov"
on_windows <- .Platform$OS.type == "windows"   # local testing only

if (!on_windows && !nzchar(Sys.getenv("MOTHERDUCK_TOKEN")))
  stop("MOTHERDUCK_TOKEN is not set")

crawl_delay <- 5   # seconds between requests, as in the site's robots.txt

# Fetch a page and parse it; returns NULL on any HTTP error
fetch_page <- function(url) {
  resp <- request(url) |>
    req_user_agent(user_agent) |>
    req_retry(max_tries = 3) |>
    req_error(is_error = function(resp) FALSE) |>
    req_perform()
  Sys.sleep(crawl_delay)
  if (resp_status(resp) != 200) {
    message("HTTP ", resp_status(resp), ": ", url)
    return(NULL)
  }
  read_html(resp_body_string(resp))
}

# ---- 1. Yesterday's full day page (Moscow time) ----------------------------
day      <- as.Date(format(Sys.time(), tz = "Europe/Moscow")) - 1
day_url  <- paste0(base, "/archive/news/day/", format(day, "%Y-%m-%d"))
day_page <- fetch_page(day_url)
if (is.null(day_page)) stop("Could not load ", day_url)

links <- day_page %>% html_elements(xpath = "//h2/a")
articles <- tibble(
  headline = html_text2(links),
  url      = url_absolute(html_attr(links, "href"), base)
) %>%
  filter(!is.na(url)) %>%
  distinct(url, .keep_all = TRUE)

cat("Found", nrow(articles), "articles for", format(day), "\n")

# ---- 2. Database ------------------------------------------------------------
con <- if (on_windows) {
  dbConnect(duckdb(), dbdir = "kommersant_local.duckdb")
} else {
  dbConnect(duckdb(shared_home = FALSE), dbdir = "md:kommersant")
}

dbExecute(con, "
  CREATE TABLE IF NOT EXISTS kommersant_articles (
    date_time TIMESTAMPTZ,
    headline  VARCHAR,
    url       VARCHAR PRIMARY KEY,
    text      VARCHAR
  )")

known    <- dbGetQuery(con, "SELECT url FROM kommersant_articles")$url
articles <- articles %>% filter(!url %in% known)
cat(nrow(articles), "new articles to scrape\n")

# ---- 3. Article text --------------------------------------------------------
get_article_text <- function(url) {
  page <- fetch_page(url)
  if (is.null(page)) return(NA_character_)

  paras <- page %>%
    html_elements(".doc-text-block__paragraph") %>%
    html_text2() %>%
    trimws() %>%
    unique()
  paras <- paras[nzchar(paras)]

  if (length(paras) == 0) {
    message("No text found: ", url)
    return(NA_character_)
  }
  paste(paras, collapse = "\n\n")
}

safe_get <- possibly(get_article_text, otherwise = NA_character_)

if (nrow(articles) > 0) {
  articles <- articles %>%
    mutate(text = map_chr(url, safe_get),
           date_time = Sys.time()) %>%
    filter(!is.na(text))

  # ---- 4. Store -------------------------------------------------------------
  dbWriteTable(con, "kommersant_articles",
               select(articles, date_time, headline, url, text),
               append = TRUE)
}

cat("Stored", nrow(articles), "articles\n")
print(dbGetQuery(con, "SELECT count(*) AS total FROM kommersant_articles"))

dbDisconnect(con, shutdown = TRUE)
