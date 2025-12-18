# FULL PIPELINE: CLEANING + TF-IDF + TOPIC MODELING + 13-CATEGORY MULTINOMIAL GLMNET + POLITICAL DETECTION

needed <- c("tidyverse","readr","stringr","janitor",
            "tidytext","SnowballC","wordcloud","topicmodels",
            "caret","glmnet","Matrix","slam","broom")
to_install <- setdiff(needed, rownames(installed.packages()))
if (length(to_install)) install.packages(to_install, dependencies = TRUE)
lapply(needed, library, character.only = TRUE)

file_id <- "15K5fJ7dQrqNIZBRzVD-eP4vR0RpbyQh0"
csv_path <- sprintf("https://drive.google.com/uc?export=download&id=%s", file_id)

TEXT_COL <- "Content"
raw <- read_csv(csv_path, locale = locale(encoding = "UTF-8"), show_col_types = FALSE)

if (!TEXT_COL %in% names(raw)) {
  candidates <- names(raw)[map_lgl(raw, ~ is.character(.x) || is.factor(.x))]
  TEXT_COL <- candidates[which.max(
    sapply(raw[candidates], function(x) mean(nchar(as.character(x)), na.rm = TRUE))
  )]
  message("Guessed text column: ", TEXT_COL)
}

if (!"Category" %in% names(raw)) {
  stop("CSV must contain a 'Category' column with one of the 13 sections.")
}

df <- raw %>%
  mutate(doc_id = row_number(),
         text = as.character(.data[[TEXT_COL]])) %>%
  select(doc_id, everything()) %>%
  mutate(text = iconv(text, from = "", to = "UTF-8"),
         text = str_squish(text)) %>%
  filter(!is.na(text), text != "") %>%
  distinct(text, .keep_all = TRUE)

categories_13 <- c(
  "Bangladesh","International","Sports","Opinion","Business","Youth","Entertainment",
  "Lifestyle","Environment","Science and Technology","Corporate","Photo","Video"
)

df <- df %>%
  mutate(Category = str_squish(as.character(Category))) %>%
  mutate(Category = case_when(
    tolower(Category) %in% tolower(categories_13) ~
      categories_13[match(tolower(Category), tolower(categories_13))],
    TRUE ~ Category
  )) %>%
  filter(!is.na(Category), Category != "") %>%
  mutate(Category = factor(Category, levels = c(categories_13, "Other")))

cat("Rows after cleaning & category normalization:", nrow(df), "\n")

clean_text <- function(x) {
  x %>%
    str_replace_all("https?://\\S+|www\\.[^\\s]+", " ") %>%
    str_replace_all("@\\w+|#\\w+", " ") %>%
    str_replace_all("[^\\p{L}\\p{N}\\s']", " ") %>%
    str_to_lower() %>%
    str_squish()
}
df <- df %>% mutate(text_clean = clean_text(text))

data(stop_words)
custom_sw <- tibble(word = c("said","also","new","one"))

tokens <- df %>%
  unnest_tokens(word, text_clean) %>%
  anti_join(stop_words, by = "word") %>%
  anti_join(custom_sw, by = "word") %>%
  filter(nchar(word) >= 3) %>%
  mutate(stem = SnowballC::wordStem(word, language = "en"))

word_freq <- tokens %>% count(stem, sort = TRUE)

# Bar plot
top_n <- 25
p <- word_freq %>%
  slice_max(n, n = top_n) %>%
  ggplot(aes(x = reorder(stem, n), y = n)) +
  geom_col() +
  coord_flip() +
  labs(title = paste("Top", top_n, "words (by frequency)"),
       x = "Word (stem)", y = "Count") +
  theme_minimal()
ggsave("top_words_bar.png", p, width = 7, height = 5, dpi = 300)

# Word cloud
wc_df <- word_freq %>% filter(n > 1)
png("wordcloud.png", width = 1200, height = 900, res = 150)
par(mar = c(1,1,1,1))
wordcloud(words = wc_df$stem, freq = wc_df$n, max.words = 200, random.order = FALSE)
dev.off()

tfidf <- tokens %>%
  count(doc_id, stem) %>%
  bind_tf_idf(term = stem, document = doc_id, n = n) %>%
  arrange(desc(tf_idf))

dtm_tfidf <- tfidf %>% cast_dtm(document = doc_id, term = stem, value = tf_idf)
dtm_counts <- tokens %>% count(doc_id, stem) %>% cast_dtm(document = doc_id, term = stem, value = n)

dtm_to_dgC <- function(dtm) {
  Matrix::sparseMatrix(
    i = dtm$i,
    j = dtm$j,
    x = dtm$v,
    dims = c(dtm$nrow, dtm$ncol),
    dimnames = dimnames(dtm)
  )
}

set.seed(1234)
k <- 3
lda_model <- LDA(dtm_counts, k = k, control = list(seed = 1234))
topic_terms <- tidy(lda_model, matrix = "beta") %>%
  group_by(topic) %>%
  slice_max(beta, n = 10) %>%
  ungroup()

cat_counts <- table(df$Category)
rare_cats <- names(cat_counts[cat_counts < 2])
if (length(rare_cats) > 0) {
  message("Merging rare categories into 'Other': ", paste(rare_cats, collapse = ", "))
  df$Category <- as.character(df$Category)
  df$Category[df$Category %in% rare_cats] <- "Other"
  df$Category <- factor(df$Category)
}

set.seed(123)
train_idx <- createDataPartition(df$Category, p = 0.8, list = FALSE)

x_train_dtm <- dtm_tfidf[train_idx, ]
x_test_dtm  <- dtm_tfidf[-train_idx, ]
y_train <- df$Category[train_idx]
y_test  <- df$Category[-train_idx]

X_train <- dtm_to_dgC(x_train_dtm)
X_test  <- dtm_to_dgC(x_test_dtm)

# -------------------------------
# 9) Multinomial glmnet
# -------------------------------
cvfit_multi <- cv.glmnet(X_train, y = y_train, family = "multinomial", type.measure = "class")
lambda_multi <- cvfit_multi$lambda.min

pred_multi <- predict(cvfit_multi, newx = X_test, s = lambda_multi, type = "class")
pred_multi <- factor(pred_multi[,1], levels = levels(y_test))
conf_mat_multi <- confusionMatrix(pred_multi, y_test)
cat("\nMultinomial (glmnet) — Confusion Matrix & Accuracy:\n")
print(conf_mat_multi)

political_keywords <- c(
  "election","minister","government","policy","parliament","politics","party",
  "mp","mps","cabinet","bill","opposition","ruling","vote","campaign","campaigning",
  "president","prime minister","home ministry","foreign ministry","diplomatic","diplomacy",
  "assembly","senate","congress"
)

df$IsPolitical <- ifelse(
  grepl(paste(political_keywords, collapse = "|"), df$text_clean, ignore.case = TRUE),
  "Yes","No"
) %>% factor(levels = c("No","Yes"))

ybin_train <- df$IsPolitical[train_idx]
ybin_test  <- df$IsPolitical[-train_idx]
ybin_train_num <- ifelse(ybin_train == "Yes", 1, 0)

cvfit_bin <- cv.glmnet(X_train, ybin_train_num, family = "binomial", type.measure = "class", alpha = 1)
lambda_bin <- cvfit_bin$lambda.min

prob_bin <- predict(cvfit_bin, newx = X_test, s = lambda_bin, type = "response")[,1]
pred_bin <- ifelse(prob_bin > 0.5, "Yes", "No") %>% factor(levels = c("No","Yes"))

conf_mat_bin <- confusionMatrix(pred_bin, ybin_test)
cat("\nPolitical vs Non-Political (glmnet) — Confusion Matrix & Accuracy:\n")
print(conf_mat_bin)

write_csv(df,        "cleaned_article_text_ProthomAlo.csv")
write_csv(word_freq, "top_article_words.csv")
write_csv(tfidf,     "tfidf_by_doc_ProthomAlo_June24&25.csv")

cat("Saved files:\n",
    "- cleaned_article_text_ProthomAlo.csv\n",
    "- top_article_words.csv\n",
    "- tfidf_by_doc_ProthomAlo_June24&25.csv\n",
    "- top_words_bar.png\n",
    "- wordcloud.png\n")
