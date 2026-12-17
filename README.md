# Earthquake Sentiment Analysis

How did people talk about the February 2023 Kahramanmaraş earthquakes on Twitter? This project cleans 28,846 tweets in R and measures the balance of positive and negative language.

It is the code behind a peer-reviewed article:

> Yetimoğlu, E., & Karahan Adalı, G. (2025). *Sentiment Analysis on Social Media During Crisis Events: The Case of Kahramanmaraş Earthquake.* AJIT-e: Academic Journal of Information Technology, 16(1), 52–68. [Read the article](https://dergipark.org.tr/tr/pub/ajit-e/article/1560635)

## Key findings

- **Negative words outweighed positive ones:** 7.79% vs. 5.20% of 141,636 words.
- **54% of tweets with sentiment words leaned negative,** 37% leaned positive and 9% were balanced.
- **Support was also prominent.** "Support" (806) was the most frequent sentiment word, ahead of "death" (734) and "toll" (701).

![Share of negative and positive words](figures/sentiment_share.png)

![Most frequent negative and positive words](figures/top_sentiment_words.png)

![Sentiment score per tweet](figures/tweet_scores.png)

## Method

1. **Clean:** remove mentions, links, hashtags, emoji, HTML, punctuation and numbers, expand common slang, and drop repeated and empty rows (28,846 → 22,178 tweets).
2. **Tokenize:** split tweets into words and remove English stop words.
3. **Score:** match words against the Bing sentiment lexicon.

## Run it

1. Download [Turkey Earthquake Tweets](https://www.kaggle.com/datasets/gpreda/turkey-earthquake-tweets) from Kaggle and save the CSV as `data/turkey_earthquake_tweets.csv`.
2. Install the packages: `install.packages(c("dplyr", "ggplot2", "tidytext"))`
3. From the project folder, run:

```bash
Rscript R/01_clean.R
Rscript R/02_analyze.R
```

The tweets are not included here because they contain other people's posts.

## Limitations

- The lexicon reads words one at a time, so it misses sarcasm, negation and context.
- It covers English only, so reactions written in Turkish are largely missing.
- Event words such as "death" and "disaster" count as negative even in neutral news reports.
- Some markup survives cleaning. "amp", for example, comes from the HTML code `&amp;`.

## Tools

R, dplyr, tidytext, ggplot2
