# Step 8: important nodes.
# Degree, strength, betweenness, closeness and eigenvector centrality for every word and
# emoji node, compared with how often the node occurs (its frequency). Run after step 3.
#
# What the measures mean in this network (bipartite: words only link to emojis):
#  - degree      : number of DIFFERENT partners (an emoji's degree = how many distinct words it
#                  appears with). High = used in many different contexts.
#  - strength    : sum of edge weights = total word-emoji co-occurrences.
#  - betweenness : how often the node lies on shortest paths between other nodes; high =
#                  a bridge between otherwise separate groups of words/emojis.
#  - closeness   : how near the node is to all others (1 / average distance).
#  - eigenvector : high if linked (strongly) to nodes that are themselves well linked.
# For paths (betweenness, closeness) igraph treats weights as DISTANCES, so we use
# distance = 1 / weight: pairs that co-occur often are "close".
source("R/config.R")
library(igraph)

MIN_TWEETS_RESID <- 10   # frequency comparison: only list nodes in at least this many tweets

edges <- read.csv(file.path(proc_dir, "edges_word_emoji.csv"), fileEncoding = "UTF-8",
                  stringsAsFactors = FALSE)
posts <- readRDS(file.path(proc_dir, "posts_clean.rds"))

g <- graph_from_data_frame(edges, directed = FALSE)
V(g)$type <- V(g)$name %in% edges$emoji          # TRUE = emoji, FALSE = word
is_e <- V(g)$type
w    <- E(g)$weight
comp <- components(g)

# Frequency = number of network tweets (train tweets with a kept word AND a kept emoji)
tr <- posts[posts$split == "train" & lengths(posts$words) > 0 & lengths(posts$emojis) > 0, ]
freq_tab <- table(c(unlist(lapply(tr$words, unique)), unlist(lapply(tr$emojis, unique))))

cent <- data.frame(
  name        = V(g)$name,
  type        = ifelse(is_e, "emoji", "word"),
  n_tweets    = as.integer(freq_tab[V(g)$name]),
  degree      = degree(g),
  strength    = strength(g),
  betweenness = betweenness(g, weights = 1 / w, normalized = TRUE),
  closeness   = closeness(g, weights = 1 / w, normalized = TRUE),  # graph is connected (see summary)
  eigenvector = eigen_centrality(g, weights = w)$vector,
  stringsAsFactors = FALSE)

metrics <- c("degree", "strength", "betweenness", "closeness", "eigenvector")
for (m in metrics) {    # rank within node type (1 = most central)
  cent[[paste0(m, "_rank")]] <- ave(-cent[[m]], cent$type, FUN = function(x) rank(x, ties.method = "min"))
}

# Degree relative to frequency: regress log(degree) on log(frequency) within each node type.
# degree_vs_expected = observed degree / degree expected for a node this frequent.
#   > 1: linked to MORE different partners than its frequency predicts (a generalist)
#   < 1: concentrated on FEWER partners (a specialist: tends to appear with the same words)
cent$degree_vs_expected <- NA_real_
for (t in c("emoji", "word")) {
  i <- cent$type == t
  fit <- lm(log(degree) ~ log(n_tweets), data = cent[i, ])
  cent$degree_vs_expected[i] <- exp(residuals(fit))
}
cent <- cent[order(cent$type, cent$degree_rank, cent$name), ]
write.csv(cent, file.path(res_dir, "centrality.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---- Summary ------------------------------------------------------------------
nW <- sum(!is_e); nM <- sum(is_e); n_edges <- ecount(g)
dW <- cent$degree[cent$type == "word"]; dM <- cent$degree[cent$type == "emoji"]
top5e <- head(cent$name[cent$type == "emoji"], 5)
touch5 <- edges$emoji %in% top5e
fmt <- function(x, d = 3) formatC(x, digits = d, format = "f")
top_list <- function(t, m, k = 10) {
  x <- cent[cent$type == t, ]; x <- head(x[order(-x[[m]]), ], k)
  paste0(x$name, " (", if (m %in% c("degree", "strength")) x[[m]] else fmt(x[[m]]), ")", collapse = ", ")
}
spear <- function(t, m) {
  x <- cent[cent$type == t, ]
  fmt(cor(x[[m]], x$n_tweets, method = "spearman"), 2)
}
resid_list <- function(t, high = TRUE, k = 6) {
  x <- cent[cent$type == t & cent$n_tweets >= MIN_TWEETS_RESID, ]
  x <- head(x[order(if (high) -x$degree_vs_expected else x$degree_vs_expected), ], k)
  paste0(x$name, " (", fmt(x$degree_vs_expected, 2), "x; degree ", x$degree, ", ",
         x$n_tweets, " tweets)", collapse = ", ")
}
summary_lines <- c(
  paste("Word nodes:", nW, "| Emoji nodes:", nM, "| Edges:", n_edges,
        "| Connected components:", comp$no, "(largest:", max(comp$csize), "nodes)"),
  paste("Density (edges / possible word-emoji pairs):", fmt(n_edges / (nW * nM))),
  paste0("Average degree - words: ", fmt(mean(dW), 2), " (", fmt(100 * mean(dW) / nM, 1),
         "% of the ", nM, " emojis); median ", median(dW), ", max ", max(dW)),
  paste0("Average degree - emojis: ", fmt(mean(dM), 2), " (", fmt(100 * mean(dM) / nW, 1),
         "% of the ", nW, " words); median ", median(dM), ", max ", max(dM)),
  paste0("Edges touching the 5 highest-degree emojis (", paste(top5e, collapse = " "), "): ",
         fmt(100 * mean(touch5), 1), "% of edges, ",
         fmt(100 * sum(edges$weight[touch5]) / sum(edges$weight), 1), "% of total weight"),
  paste0("Edges seen in only one tweet (weight 1): ", fmt(100 * mean(edges$weight == 1), 1), "%"),
  "",
  "Top 10 by each measure:",
  unlist(lapply(c("emoji", "word"), function(t) c(
    paste0("  ", toupper(t), "S"),
    paste0("    ", metrics, ": ", sapply(metrics, function(m) top_list(t, m)))))),
  "",
  "Spearman correlation of each measure with frequency (n_tweets):",
  paste0("  emojis: ", paste(metrics, sapply(metrics, function(m) spear("emoji", m)), collapse = ", ")),
  paste0("  words : ", paste(metrics, sapply(metrics, function(m) spear("word", m)), collapse = ", ")),
  "",
  paste0("Degree relative to frequency (nodes in >= ", MIN_TWEETS_RESID, " tweets):"),
  paste("  emojis, more partners than expected:", resid_list("emoji", TRUE)),
  paste("  emojis, fewer partners than expected:", resid_list("emoji", FALSE)),
  paste("  words, more partners than expected:", resid_list("word", TRUE)),
  paste("  words, fewer partners than expected:", resid_list("word", FALSE))
)
writeLines(summary_lines, file.path(res_dir, "centrality_summary.txt"), useBytes = TRUE)
cat(summary_lines, sep = "\n")

# ---- Figure: degree vs frequency -------------------------------------------------
open_dev <- function(file, w, h) {
  path <- file.path(fig_dir, file)
  if (requireNamespace("ragg", quietly = TRUE)) {
    ragg::agg_png(path, width = w, height = h, units = "in", res = 200)
  } else png(path, width = w, height = h, units = "in", res = 200)
}
open_dev("degree_vs_frequency.png", 12, 5.5)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1))
for (t in c("emoji", "word")) {
  x <- cent[cent$type == t, ]
  plot(x$n_tweets, x$degree, log = "xy", pch = 16, col = adjustcolor("grey30", 0.5),
       xlab = "Number of network tweets containing the node (log scale)",
       ylab = "Degree (log scale)",
       main = paste0(if (t == "emoji") "Emoji" else "Word", " nodes: degree vs frequency (Spearman ",
                     spear(t, "degree"), ")"))
  fit <- lm(log(degree) ~ log(n_tweets), data = x)
  xs <- exp(seq(log(min(x$n_tweets)), log(max(x$n_tweets)), length.out = 50))
  lines(xs, exp(predict(fit, data.frame(n_tweets = xs))), col = "#B2182B", lwd = 2)
  lab <- unique(c(head(x$name[order(-x$degree)], 6),
                  head(x$name[x$n_tweets >= MIN_TWEETS_RESID][order(-x$degree_vs_expected[x$n_tweets >= MIN_TWEETS_RESID])], 3),
                  head(x$name[x$n_tweets >= MIN_TWEETS_RESID][order(x$degree_vs_expected[x$n_tweets >= MIN_TWEETS_RESID])], 3)))
  j <- match(lab, x$name)
  text(x$n_tweets[j], x$degree[j], x$name[j], pos = 3, cex = if (t == "emoji") 1.2 else 0.8)
}
dev.off()
