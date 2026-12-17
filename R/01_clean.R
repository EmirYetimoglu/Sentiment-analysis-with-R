# Clean the raw tweets and save the result to data/tweets_clean.rds
# Input: data/turkey_earthquake_tweets.csv (download from Kaggle, see README)

library(dplyr)

slang <- c(
  lol = "laughing out loud", u = "you", btw = "by the way",
  omg = "oh my god", brb = "be right back", afaik = "as far as I know",
  tbh = "to be honest", imho = "in my humble opinion"
)

expand_slang <- function(x) {
  vapply(strsplit(x, "\\s+"), function(words) {
    hit <- words %in% names(slang)
    words[hit] <- slang[words[hit]]
    paste(words, collapse = " ")
  }, character(1))
}

clean_text <- function(x) {
  x <- gsub("@\\w+", "", x)                # mentions
  x <- gsub("http[^[:space:]]*", "", x)    # URLs
  x <- gsub("#\\S+", "", x)                # hashtags
  x <- gsub("[\u2600-\u27BF\U00010100-\U0010FFFF]", "", x, perl = TRUE) # emoji
  x <- gsub("<.*?>", "", x)                # HTML tags
  x <- gsub("[[:punct:]]", "", x)
  x <- gsub("\\d+", "", x)
  x <- trimws(tolower(x))
  expand_slang(x)
}

clean_tweets <- function(tweets) {
  tweets <- mutate(tweets, text = clean_text(text))
  key <- tweets[, c("id", "text", "date")]
  # Every copy of a repeated row is dropped, as in the published analysis
  repeated <- duplicated(key) | duplicated(key, fromLast = TRUE)
  tweets[!repeated & !is.na(tweets$text) & tweets$text != "", ]
}

if (sys.nframe() == 0) {
  raw <- read.csv("data/turkey_earthquake_tweets.csv",
                  colClasses = c(id = "character"), encoding = "UTF-8")
  clean <- clean_tweets(raw)
  cat("Raw rows:    ", nrow(raw), "\nCleaned rows:", nrow(clean), "\n")
  saveRDS(select(clean, id, date, text), "data/tweets_clean.rds")
}
