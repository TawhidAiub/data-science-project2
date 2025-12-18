# Web Scraping News Article from Prothom Alo English (01 June 2024 - 10th August 2025)

library(rvest)
library(dplyr)
library(httr)

output_path <- "E:/AIUB/AIUB ( PDF)/Sem 11/prothomalo_selected_month-2024.csv" # Set the directory

out_dir <- dirname(output_path)
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

search_urls <- c(
  "https://en.prothomalo.com/search?published-after=1717178400000&published-before=1717264799999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1717264800000&published-before=1717351199999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1717351200000&published-before=1717437599999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1717437600000&published-before=1717523999999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1717524000000&published-before=1717610399999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1717610400000&published-before=1717696799999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1717696800000&published-before=1717783199999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1717783200000&published-before=1717869599999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1717869600000&published-before=1717955999999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1717956000000&published-before=1718042399999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1718042400000&published-before=1718128799999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1718128800000&published-before=1718215199999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1718215200000&published-before=1718301599999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1718301600000&published-before=1718387999999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1718388000000&published-before=1718474399999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1718474400000&published-before=1718560799999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1718560800000&published-before=1718647199999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1718647200000&published-before=1718733599999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1718733600000&published-before=1718819999999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1718820000000&published-before=1718906399999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1718906400000&published-before=1718992799999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1718992800000&published-before=1719079199999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1719079200000&published-before=1719165599999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1719165600000&published-before=1719251999999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1719252000000&published-before=1719338399999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1719338400000&published-before=1719424799999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1719424800000&published-before=1719511199999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1719511200000&published-before=1719597599999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1719597600000&published-before=1719683999999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1719684000000&published-before=1719770399999&type=text%2Cteam-bio%2Clisticle%2C&sort=published-at%3Aasc",
  "https://en.prothomalo.com/search?published-after=1719770400000&published-before=1719856799999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1719856800000&published-before=1719943199999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1719943200000&published-before=1720029599999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1720029600000&published-before=1720115999999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1720116000000&published-before=1720202399999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1720202400000&published-before=1720288799999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1720288800000&published-before=1720375199999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1720375200000&published-before=1720461599999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1720461600000&published-before=1720547999999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1720548000000&published-before=1720634399999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1720634400000&published-before=1720720799999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1720720800000&published-before=1720807199999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1720807200000&published-before=1720893599999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1720893600000&published-before=1720979999999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1720980000000&published-before=1721066399999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1721066400000&published-before=1721152799999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1721152800000&published-before=1721239199999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1721239200000&published-before=1721325599999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1721325600000&published-before=1721411999999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1721412000000&published-before=1721498399999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1721498400000&published-before=1721584799999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1721584800000&published-before=1721671199999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1721671200000&published-before=1721757599999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1721757600000&published-before=1721843999999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1721844000000&published-before=1721930399999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1721930400000&published-before=1722016799999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1722016800000&published-before=1722103199999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1722103200000&published-before=1722189599999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1722189600000&published-before=1722275999999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1722276000000&published-before=1722362399999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1722362400000&published-before=1722448799999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1722448800000&published-before=1722535199999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1722535200000&published-before=1722621599999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1722621600000&published-before=1722707999999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1722708000000&published-before=1722794399999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1722794400000&published-before=1722880799999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1722967200000&published-before=1723053599999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1723053600000&published-before=1723139999999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1723140000000&published-before=1723226399999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C",
  "https://en.prothomalo.com/search?published-after=1723226400000&published-before=1723312799999&sort=published-at%3Aasc&type=text%2Cteam-bio%2Clisticle%2C"
)

headers <- add_headers(
  `User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/119 Safari/537.36",
  `Accept-Language` = "en-US,en;q=0.9"
)

all_links <- character(0)
for (u in search_urls) {
  message("Fetching listing: ", u)
  Sys.sleep(sample(2:4, 1))
  res <- tryCatch(GET(u, headers, timeout(20)), error = function(e) { message("GET error: ", e$message); NULL })
  if (is.null(res) || http_error(res)) {
    message("Skipping (failed request): ", u)
    next
  }
  page <- read_html(res)
  raw_links <- page %>% html_nodes("h3 a") %>% html_attr("href") %>% na.omit()
  if (length(raw_links) == 0) next
  
  fixed_links <- ifelse(grepl("^https?://", raw_links), raw_links,
                        ifelse(startsWith(raw_links, "/"),
                               paste0("https://en.prothomalo.com", raw_links),
                               paste0("https://en.prothomalo.com/", raw_links)))
  all_links <- unique(c(all_links, fixed_links))
  message("  --> found ", length(raw_links), " links (cumulative: ", length(all_links), ")")
}

message("Total unique article links collected: ", length(all_links))

scrape_article <- function(article_url) {
  Sys.sleep(sample(1:2, 1)) # polite delay
  message("Scraping article: ", article_url)
  res <- tryCatch(GET(article_url, headers, timeout(20)), error = function(e) { message("  GET error: ", e$message); NULL })
  if (is.null(res) || http_error(res)) {
    message("  Failed to load article (HTTP error): ", article_url)
    return(NULL)
  }
  art <- read_html(res)
  
  title <- art %>% html_node("h1") %>% html_text(trim = TRUE)
  if (is.na(title) || length(title) == 0) {
    title <- art %>% html_node("meta[property='og:title']") %>% html_attr("content")
  }
  if (is.null(title)) title <- NA_character_
  
  date_text_nodes <- art %>% html_nodes(xpath = "//*[contains(text(), 'Updated:') or contains(text(), 'Published:')]")
  date_time <- NA_character_
  if (length(date_text_nodes) > 0) {
    dt_text <- date_text_nodes %>% html_text(trim = TRUE) %>% .[1]
    dt_text <- sub("^Updated:\\s*", "", dt_text)
    dt_text <- sub("^Published:\\s*", "", dt_text)
    date_time <- dt_text
  } else {
    meta_dt <- art %>% html_node("meta[property='article:published_time']") %>% html_attr("content")
    if (!is.null(meta_dt)) date_time <- meta_dt
  }
  
  paras <- art %>% html_nodes("p") %>% html_text(trim = TRUE)
  if (length(paras) == 0) paras <- character(0)
  
  paras_filtered <- paras[!grepl("^\\s*$", paras)]
  paras_filtered <- paras_filtered[!grepl("file photo|Photo:|Image:|Advertisement|Updated:", paras_filtered, ignore.case = TRUE)]
  
  content <- if (length(paras_filtered) > 0) paste(paras_filtered, collapse = "\n\n") else NA_character_
  
  data.frame(
    Title = as.character(title),
    DateTime = as.character(date_time),
    Content = as.character(content),
    Link = as.character(article_url),
    stringsAsFactors = FALSE
  )
}

results_list <- vector("list", length(all_links))
idx <- 0
for (link in all_links) {
  idx <- idx + 1
  row <- tryCatch(scrape_article(link), error = function(e) { message("Error scraping: ", e$message); NULL })
  results_list[[idx]] <- row
}

df <- bind_rows(results_list)
message("Total articles scraped (rows): ", nrow(df))

write.csv(df, file = output_path, row.names = FALSE, fileEncoding = "UTF-8")
message("Saved CSV to: ", output_path)
