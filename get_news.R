library(rvest)
library(polite)
library(purrr)
library(dplyr)
library(DBI)
library(duckdb)

base <- "https://www.kommersant.ru"
host <- bow(base, user_agent = "V. Trunov", delay = 5)

day_path <- paste0("archive/news/day/", format(Sys.Date(), "%Y-%m-%d"))
day_page <- nod(host, path = day_path) %>% scrape()

links <- day_page %>% html_elements(xpath = "//h2/a")
articles <- tibble(
  headline = html_text2(links),
  url      = url_absolute(html_attr(links, "href"), base)
) %>%
  filter(!is.na(url)) %>%
  distinct(url, .keep_all = TRUE)

cat("Found", nrow(articles), "articles\n")

get_article_text <- function(url) {
  path <- sub("\\?.*$", "", sub("^https?://[^/]+/", "", url))
  page <- nod(host, path = path) %>% scrape()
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

articles <- articles %>%
  mutate(text = map_chr(url, safe_get, .progress = TRUE),
         date_time = Sys.time()) %>%
  filter(!is.na(text))

known <- dbGetQuery(con, "SELECT url FROM kommersant_articles")$url
articles <- articles %>% filter(!url %in% known)

con <- dbConnect(duckdb(), dbdir = "md:")
dbExecute(con, "CREATE DATABASE IF NOT EXISTS kommersant")
dbExecute(con, "USE kommersant")
dbExecute(con, "
  CREATE TABLE IF NOT EXISTS kommersant_articles (
    date_time TIMESTAMPTZ,
    headline  VARCHAR,
    url       VARCHAR,
    text      VARCHAR
  )")
dbWriteTable(con, "kommersant_articles",
             select(articles, date_time, headline, url, text),
             append = TRUE)

res <- dbGetQuery(con, "SELECT date_time, headline, left(text, 100) AS preview
                        FROM kommersant_articles")
print(res)


cat(get_article_text("https://www.kommersant.ru/doc/9166247"))
