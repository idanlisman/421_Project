# Step 10: which word-emoji pairs are genuinely associated?
# Raw co-occurrence counts (the edge weights) favour common words and emojis: a word that is
# everywhere co-occurs with 😂 a lot simply because both are frequent. PMI corrects for that.
#
#   PMI(w, e) = log2( n_we * N / (n_w * n_e) )
#     N    = network tweets (train tweets with a kept word AND a kept emoji)
#     n_w  = tweets containing word w;  n_e = tweets containing emoji e
#     n_we = tweets containing both (= the edge weight)
#   PMI > 0: together more often than chance (each +1 = twice as often); PMI < 0: less often.
#   PPMI = max(PMI, 0).
# PMI is unreliable for rare pairs (two words seen once, together, get a huge PMI), so pairs are
# only tested if n_we >= MIN_PAIR, using a one-sided Fisher exact test (hypergeometric:
# "do they co-occur more than chance?"), with Benjamini-Hochberg correction over all tested pairs.
# For significant pairs we also report the emotion labels of the tweets containing both
# (descriptive only: these are small groups of tweets). Run after step 3.
source("R/config.R")

MIN_PAIR <- 3      # minimum number of tweets containing both to test a pair
ALPHA    <- 0.05

edges <- read.csv(file.path(proc_dir, "edges_word_emoji.csv"), fileEncoding = "UTF-8",
                  stringsAsFactors = FALSE)
posts <- readRDS(file.path(proc_dir, "posts_clean.rds"))
tr <- posts[posts$split == "train" & lengths(posts$words) > 0 & lengths(posts$emojis) > 0, ]
N  <- nrow(tr)
n_w_tab <- table(unlist(lapply(tr$words, unique)))
n_e_tab <- table(unlist(lapply(tr$emojis, unique)))
stopifnot(sum(edges$weight) == sum(lengths(tr$words) * lengths(tr$emojis)))  # same tweets as step 3

pairs <- data.frame(word = edges$word, emoji = edges$emoji, n_we = edges$weight,
                    n_w = as.integer(n_w_tab[edges$word]), n_e = as.integer(n_e_tab[edges$emoji]),
                    stringsAsFactors = FALSE)
pairs$expected <- pairs$n_w * pairs$n_e / N           # co-occurrences expected by chance
pairs$pmi  <- log2(pairs$n_we / pairs$expected)
pairs$ppmi <- pmax(pairs$pmi, 0)

# One-sided Fisher exact test: P(X >= n_we) when X ~ hypergeometric(N, n_w, n_e)
pairs$tested <- pairs$n_we >= MIN_PAIR
pairs$p <- NA_real_; pairs$q <- NA_real_
t_i <- pairs$tested
pairs$p[t_i] <- phyper(pairs$n_we[t_i] - 1, pairs$n_w[t_i], N - pairs$n_w[t_i], pairs$n_e[t_i],
                       lower.tail = FALSE)
pairs$q[t_i] <- p.adjust(pairs$p[t_i], method = "BH")
pairs$significant <- !is.na(pairs$q) & pairs$q < ALPHA

# Emotion labels of the tweets containing both (only for significant pairs)
pairs$emotions_of_tweets <- ""
for (i in which(pairs$significant)) {
  has <- vapply(seq_len(N), function(k) pairs$word[i] %in% tr$words[[k]] &&
                  pairs$emoji[i] %in% tr$emojis[[k]], logical(1))
  share <- colMeans(as.matrix(tr[has, emotion_cols, drop = FALSE]))
  share <- sort(share[share >= 0.5], decreasing = TRUE)
  pairs$emotions_of_tweets[i] <- if (length(share) == 0) "(no label in >= 50%)" else
    paste0(names(share), " ", round(100 * share), "%", collapse = ", ")
}
pairs <- pairs[order(-pairs$significant, -pairs$pmi, -pairs$n_we), ]
write.csv(pairs, file.path(res_dir, "pairs_pmi.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---- Summary -------------------------------------------------------------------------
fmt <- function(x, d = 2) formatC(x, digits = d, format = "f")
show <- function(x) paste0("  ", x$word, " + ", x$emoji, ": ", x$n_we, " tweets (expected ",
                           fmt(x$expected, 1), "), PMI ", fmt(x$pmi),
                           ifelse(x$significant, paste0(", q = ", fmt(x$q, 3)), ""),
                           ifelse(x$emotions_of_tweets != "", paste0(" | ", x$emotions_of_tweets), ""))
by_count <- head(pairs[order(-pairs$n_we, -pairs$pmi), ], 12)
by_pmi   <- head(pairs[pairs$significant, ][order(-pairs$pmi[pairs$significant]), ], 15)
sig <- pairs[pairs$significant, ]
per_emoji <- sort(table(sig$emoji), decreasing = TRUE)
summary_lines <- c(
  paste("Network tweets (N):", N, "| word-emoji pairs (edges):", nrow(pairs)),
  paste0("Pairs with n_we >= ", MIN_PAIR, " (tested): ", sum(pairs$tested), " (",
         fmt(100 * mean(pairs$tested), 1), "% of pairs)"),
  paste0("Significant (one-sided Fisher, BH q < ", ALPHA, "): ", nrow(sig)),
  paste0("Tested pairs with PMI > 0: ", sum(pairs$tested & pairs$pmi > 0), " | PMI <= 0: ",
         sum(pairs$tested & pairs$pmi <= 0)),
  paste0("Spearman correlation of raw count with PMI (tested pairs): ",
         fmt(cor(pairs$n_we[t_i], pairs$pmi[t_i], method = "spearman"))),
  "",
  "Top pairs by RAW COUNT (what the edge weights emphasise):", show(by_count),
  "",
  "Top SIGNIFICANT pairs by PMI (genuinely associated):", show(by_pmi),
  "",
  "Emojis with the most significant word partners:",
  paste0("  ", names(per_emoji), " ", as.integer(per_emoji), ": ",
         sapply(names(per_emoji), function(e) paste(head(sig$word[sig$emoji == e], 6), collapse = ", ")))
)
writeLines(summary_lines, file.path(res_dir, "pmi_summary.txt"), useBytes = TRUE)
cat(summary_lines, sep = "\n")

# ---- Figure: raw count vs PMI ----------------------------------------------------------
open_dev <- function(file, w, h) {
  path <- file.path(fig_dir, file)
  if (requireNamespace("ragg", quietly = TRUE)) {
    ragg::agg_png(path, width = w, height = h, units = "in", res = 200)
  } else png(path, width = w, height = h, units = "in", res = 200)
}
x <- pairs[pairs$tested, ]
open_dev("pmi_vs_count.png", 10, 7)
par(mar = c(4.5, 4.5, 4, 1))
set.seed(1)
jit <- jitter(x$n_we, amount = 0.15)
plot(jit, x$pmi, log = "x", pch = 16,
     col = ifelse(x$significant, adjustcolor("#B2182B", 0.8), adjustcolor("grey40", 0.4)),
     xlab = "Tweets containing both (raw co-occurrence count, log scale)",
     ylab = "PMI (log2 of observed / expected)",
     main = paste0("Word-emoji pairs seen in >= ", MIN_PAIR, " tweets: raw count vs PMI\n",
                   "(red = significant association, q < ", ALPHA, "; 0 = chance level)"))
abline(h = 0, lty = 2, col = "grey30")
lab <- unique(c(head(order(-x$n_we), 5), head(which(x$significant)[order(-x$pmi[x$significant])], 8)))
text(jit[lab], x$pmi[lab], paste0(x$word[lab], " ", x$emoji[lab]), pos = 4, cex = 0.9, xpd = TRUE)
dev.off()
