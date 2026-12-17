# Word frequency and lexicon-based sentiment analysis
# Input: data/tweets_clean.rds (created by R/01_clean.R)

library(dplyr)
library(ggplot2)
library(tidytext)

pal <- c(negative = "#B5483A", positive = "#2F7F79")
theme_set(theme_minimal(base_size = 13) +
            theme(panel.grid.minor = element_blank(),
                  plot.title = element_text(face = "bold")))
save_fig <- function(name, plot, h = 5) {
  ggsave(file.path("figures", name), plot, width = 8, height = h,
         dpi = 150, bg = "white")
}

tweets <- readRDS("data/tweets_clean.rds")

# One row per word, without English stop words
words <- tweets %>%
  select(id, text) %>%
  unnest_tokens(word, text) %>%
  anti_join(stop_words, by = "word")

sentiment <- inner_join(words, get_sentiments("bing"), by = "word",
                        relationship = "many-to-many")

# Share of negative and positive words
share <- sentiment %>%
  count(sentiment) %>%
  mutate(percent = 100 * n / nrow(words))
cat("Words after stop-word removal:", nrow(words), "\n")
print(share)

save_fig("sentiment_share.png", h = 3.2, plot =
  ggplot(share, aes(percent, sentiment, fill = sentiment)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = sprintf("%.2f%%", percent)), hjust = -0.15) +
  scale_fill_manual(values = pal) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Negative words outweigh positive ones",
       x = "Share of all words (%)", y = NULL))

# Most frequent words
save_fig("top_words.png", words %>%
  count(word, sort = TRUE) %>%
  slice_head(n = 20) %>%
  ggplot(aes(n, reorder(word, n))) +
  geom_col(fill = "#1F3A5F") +
  geom_text(aes(label = n), hjust = -0.15, size = 3.3) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "20 most frequent words", x = "Frequency", y = NULL), h = 6)

# Most frequent words per sentiment
save_fig("top_sentiment_words.png", sentiment %>%
  count(sentiment, word, sort = TRUE) %>%
  group_by(sentiment) %>%
  slice_head(n = 10) %>%
  ungroup() %>%
  ggplot(aes(n, reorder_within(word, n, sentiment), fill = sentiment)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~sentiment, scales = "free_y") +
  scale_y_reordered() +
  scale_fill_manual(values = pal) +
  labs(title = "Most frequent negative and positive words",
       x = "Frequency", y = NULL))

# Score per tweet = positive words minus negative words
scores <- sentiment %>%
  group_by(id) %>%
  summarise(score = sum(if_else(sentiment == "positive", 1, -1)))
cat("Tweets with at least one sentiment word:", nrow(scores), "\n")
cat("Below zero:", sum(scores$score < 0), " Zero:", sum(scores$score == 0),
    " Above zero:", sum(scores$score > 0), "\n")

save_fig("tweet_scores.png", scores %>%
  mutate(tone = case_when(score < 0 ~ "negative", score > 0 ~ "positive",
                          TRUE ~ "neutral")) %>%
  count(score, tone) %>%
  ggplot(aes(score, n, fill = tone)) +
  geom_col(show.legend = FALSE) +
  scale_fill_manual(values = c(pal, neutral = "#9AA3AD")) +
  labs(title = "Sentiment score per tweet",
       x = "Positive words minus negative words", y = "Tweets"))
