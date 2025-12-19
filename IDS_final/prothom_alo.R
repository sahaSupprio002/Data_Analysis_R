library(rvest)
library(lubridate)  # for date formatting

# Get proper Desktop path on Windows
get_desktop_path <- function() {
  normalizePath(file.path(Sys.getenv("USERPROFILE"), "Desktop"), winslash = "\\", mustWork = FALSE)
}

base_url <- "https://www.goal.com/en/news"
all_titles <- c()
all_dates <- c()

page_num <- 1
desktop_path <- file.path(get_desktop_path(), "goal_news_all_pages.csv")

repeat {
  if (page_num == 1) {
    url <- base_url
  } else {
    url <- paste0(base_url, "/", page_num)
  }
  
  cat("Scraping:", url, "\n")
  
  page <- tryCatch(read_html(url), error = function(e) {
    cat("Failed to read page:", e$message, "\n")
    return(NULL)
  })
  
  if (is.null(page)) break
  
  titles_nodes <- html_nodes(page, "h3[data-testid='article-card-title']")
  dates_nodes <- html_nodes(page, "time")
  
  titles <- html_text(titles_nodes, trim = TRUE)
  dates <- html_attr(dates_nodes, "datetime")
  
  if (length(titles) == 0) {
    cat("No titles found on page", page_num, "- stopping.\n")
    break
  }
  
  for (i in seq_along(titles)) {
    date_str <- ifelse(i <= length(dates), dates[i], "No date found")
    cat(sprintf("  [%d] %s | Date: %s\n", i, titles[i], date_str))
  }
  
  all_titles <- c(all_titles, titles)
  all_dates <- c(all_dates, dates)
  
  # Format date to dd-mm-yyyy
  formatted_dates <- format(as.Date(all_dates), "%d-%m-%Y")
  
  news_data <- data.frame(
    Title = all_titles,
    Date = formatted_dates,
    stringsAsFactors = FALSE
  )
  
  write_success <- tryCatch({
    write.csv(news_data, desktop_path, row.names = FALSE)
    TRUE
  }, error = function(e) {
    cat("Error saving file:", e$message, "\n")
    FALSE
  })
  
  if (write_success) {
    cat("✅ Progress saved after page", page_num, "\n")
  } else {
    cat("❌ Failed to save progress after page", page_num, "\n")
  }
  
  page_num <- page_num + 1
}

cat("✅ Scraping complete. Final data saved at:", desktop_path, "\n")
