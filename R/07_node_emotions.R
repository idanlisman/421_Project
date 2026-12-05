# Step 7: connect the SemEval emotion labels to the network's nodes.
#
# Question: for each emoji and word node, are the train tweets that contain it labelled with
# some emotions more (or less) often than tweets in the network overall?
#
# How:
#  - Population = train tweets that contain at least one emoji node (the tweets the network
#    is built from). Base rate of an emotion = share of these tweets with that label.
#  - For node X and emotion E: prevalence = share of the tweets containing X labelled E.
#    diff = prevalence - base rate;  lift = prevalence / base rate.
#  - Permutation test: shuffle whole label rows (each tweet keeps its own set of labels)
#    across tweets B times; p = share of shuffles with |diff| at least as large as observed.
#  - Benjamini-Hochberg correction within each node type (emojis, words) over all
#    node x emotion tests; significant = q < ALPHA.
#  - Only nodes in at least MIN_POSTS tweets are tested (smaller ones have too little data).
# Run after steps 3-5 (needs node_table.csv and the *_nodes_with_emotion.csv files).
source("R/config.R")
library(Matrix)

B_PERM    <- 5000   # permutations (1000 is fine while testing; use 5000 for the report)
MIN_POSTS <- 10     # minimum number of network tweets for a node to be tested
ALPHA     <- 0.05

posts <- readRDS(file.path(proc_dir, "posts_clean.rds"))
nodes <- read.csv(file.path(res_dir, "node_table.csv"), fileEncoding = "UTF-8",
                  stringsAsFactors = FALSE)
emoji_nodes <- nodes$name[nodes$type == "emoji"]
word_nodes  <- nodes$name[nodes$type == "word"]

# ---- Population and labels ------------------------------------------------------
in_net <- posts$split == "train" &
  vapply(posts$emojis, function(e) any(e %in% emoji_nodes), logical(1))
net <- posts[in_net, ]
N <- nrow(net)
Y <- as.matrix(net[, emotion_cols]); storage.mode(Y) <- "double"   # N x 11, 0/1
base <- colMeans(Y)

# ---- Tweet x node membership (1 = tweet contains the node) --------------------------
incidence <- function(sets, vocab) {
  j <- lapply(sets, function(s) match(unique(s), vocab))
  i <- rep(seq_along(sets), lengths(j)); j <- unlist(j); ok <- !is.na(j)
  sparseMatrix(i = i[ok], j = j[ok], x = 1, dims = c(length(sets), length(vocab)),
               dimnames = list(NULL, vocab))
}
G <- cbind(incidence(net$emojis, emoji_nodes), incidence(net$words, word_nodes))
node_type <- c(rep("emoji", length(emoji_nodes)), rep("word", length(word_nodes)))
n_posts <- colSums(G)
test <- n_posts >= MIN_POSTS
Gt <- G[, test, drop = FALSE]; nt <- n_posts[test]; tt <- node_type[test]

# ---- Permutation test ------------------------------------------------------------
counts  <- as.matrix(crossprod(Gt, Y))          # nodes x emotions: tweets with the label
obs     <- counts / nt                          # prevalence
dev_obs <- abs(sweep(obs, 2, base))
exceed  <- matrix(0, nrow(obs), ncol(obs))
set.seed(421)
for (b in seq_len(B_PERM)) {
  Yp  <- Y[sample.int(N), , drop = FALSE]
  nul <- as.matrix(crossprod(Gt, Yp)) / nt
  exceed <- exceed + (abs(sweep(nul, 2, base)) >= dev_obs - 1e-12)
}
p <- (exceed + 1) / (B_PERM + 1)

res <- data.frame(node = rep(rownames(obs), times = ncol(obs)),
                  type = rep(tt, times = ncol(obs)),
                  emotion = rep(colnames(obs), each = nrow(obs)),
                  n_posts = rep(nt, times = ncol(obs)),
                  n_with_label = as.vector(counts),
                  prevalence = as.vector(obs),
                  base = rep(base, each = nrow(obs)),
                  p = as.vector(p), stringsAsFactors = FALSE)
res$diff <- res$prevalence - res$base
res$lift <- res$prevalence / res$base
res$q    <- ave(res$p, res$type, FUN = function(x) p.adjust(x, method = "BH"))
res$significant <- res$q < ALPHA
res$direction <- ifelse(!res$significant, "", ifelse(res$diff > 0, "more", "less"))
res <- res[order(res$type, -res$n_posts, res$node, match(res$emotion, emotion_cols)), ]
write.csv(res, file.path(res_dir, "node_emotion_tests.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---- Agreement with the lexicons (only the 8 emotions NRC/EmoTag share) -----------------
lex <- rbind(
  read.csv(file.path(res_dir, "emoji_nodes_with_emotion.csv"), fileEncoding = "UTF-8",
           stringsAsFactors = FALSE)[, c("name", "emotions")],
  read.csv(file.path(res_dir, "word_nodes_with_emotion.csv"), fileEncoding = "UTF-8",
           stringsAsFactors = FALSE)[, c("name", "emotions")])
pos <- res[res$direction == "more" & res$emotion %in% emotag_emotions, ]
pos <- pos[order(pos$node, -pos$diff), ]
top <- pos[!duplicated(pos$node), c("node", "type", "emotion")]   # strongest significant emotion
top$lexicon <- lex$emotions[match(top$node, lex$name)]
top <- top[!is.na(top$lexicon) & top$lexicon != "", ]
lex_sets <- strsplit(top$lexicon, ";")
top$agree <- mapply(function(e, s) e %in% s, top$emotion, lex_sets)
top$chance <- lengths(lex_sets) / length(emotag_emotions)
write.csv(top, file.path(res_dir, "node_emotion_vs_lexicon.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---- Summary ---------------------------------------------------------------------
fmt <- function(x) sprintf("%.2f", x)
top_by_emotion <- function(type_sel, k = 3) {
  s <- res[res$type == type_sel & res$direction == "more", ]
  sapply(emotion_cols, function(e) {
    x <- s[s$emotion == e, ]; x <- head(x[order(-x$diff), ], k)
    if (nrow(x) == 0) "-" else paste0(x$node, " (", round(100 * x$prevalence), "%)", collapse = ", ")
  })
}
agree_line <- function(type_sel) {
  a <- top[top$type == type_sel, ]
  if (nrow(a) == 0) return(paste0(type_sel, ": no nodes to compare"))
  paste0(type_sel, ": ", sum(a$agree), " of ", nrow(a), " nodes (", round(100 * mean(a$agree)),
         "%) - chance level about ", round(100 * mean(a$chance)), "%")
}
lines <- c(
  paste("Network tweets (train, with an emoji node):", N),
  paste("Mean number of labels per tweet:", fmt(mean(rowSums(Y)))),
  "Base rates:", paste(" ", names(base), fmt(base)),
  "",
  paste("Nodes tested (in >=", MIN_POSTS, "tweets): emojis", sum(tt == "emoji"),
        "of", length(emoji_nodes), "| words", sum(tt == "word"), "of", length(word_nodes)),
  paste("Permutations:", B_PERM, "| BH within node type, q <", ALPHA),
  paste("Significant node x emotion results - emojis:", sum(res$significant & res$type == "emoji"),
        "of", sum(res$type == "emoji"), "(more:", sum(res$direction == "more" & res$type == "emoji"),
        "| less:", sum(res$direction == "less" & res$type == "emoji"), ")"),
  paste("Significant node x emotion results - words:", sum(res$significant & res$type == "word"),
        "of", sum(res$type == "word"), "(more:", sum(res$direction == "more" & res$type == "word"),
        "| less:", sum(res$direction == "less" & res$type == "word"), ")"),
  "",
  "Emojis most over-represented for each emotion (share of their tweets with the label):",
  paste0("  ", emotion_cols, ": ", top_by_emotion("emoji")),
  "",
  "Words most over-represented for each emotion:",
  paste0("  ", emotion_cols, ": ", top_by_emotion("word")),
  "",
  "Strongest significant SemEval emotion matches the lexicon emotion (8 shared emotions):",
  paste(" ", agree_line("emoji")), paste(" ", agree_line("word"))
)
writeLines(lines, file.path(res_dir, "node_emotion_summary.txt"), useBytes = TRUE)
cat(lines, sep = "\n")

# ---- Heatmaps: difference from base rate, in percentage points ------------------------
open_dev <- function(file, w, h) {
  path <- file.path(fig_dir, file)
  if (requireNamespace("ragg", quietly = TRUE)) {
    ragg::agg_png(path, width = w, height = h, units = "in", res = 200)
  } else png(path, width = w, height = h, units = "in", res = 200)
}
plot_heat <- function(type_sel, file, max_rows = 40) {
  ord <- head(names(sort(nt[tt == type_sel], decreasing = TRUE)), max_rows)
  if (length(ord) == 0) return(invisible())
  d <- res[res$type == type_sel & res$node %in% ord, ]
  M <- matrix(NA_real_, length(ord), length(emotion_cols), dimnames = list(ord, emotion_cols))
  S <- matrix(FALSE, length(ord), length(emotion_cols), dimnames = list(ord, emotion_cols))
  M[cbind(d$node, d$emotion)] <- 100 * d$diff
  S[cbind(d$node, d$emotion)] <- d$significant
  M <- M[nrow(M):1, , drop = FALSE]; S <- S[nrow(S):1, , drop = FALSE]   # first row on top
  lim <- max(abs(M), na.rm = TRUE)
  brk <- seq(-lim, lim, length.out = 22)
  pal <- colorRampPalette(c("#2166AC", "white", "#B2182B"))(21)
  open_dev(file, 8, 2 + 0.28 * nrow(M))
  par(mar = c(7, 7, 4, 1))
  image(seq_len(ncol(M)), seq_len(nrow(M)), t(M), col = pal, breaks = brk, axes = FALSE,
        xlab = "", ylab = "",
        main = paste0(if (type_sel == "emoji") "Emojis" else "Words",
                      ": % of their tweets with each label minus the base rate\n",
                      "(red = more often, blue = less often; * = significant, q < ", ALPHA, ")"))
  axis(1, at = seq_len(ncol(M)), labels = colnames(M), las = 2, tick = FALSE)
  axis(2, at = seq_len(nrow(M)), labels = rownames(M), las = 1, tick = FALSE,
       cex.axis = if (type_sel == "emoji") 1.2 else 0.8)
  idx <- which(S, arr.ind = TRUE)
  if (nrow(idx) > 0) text(idx[, 2], idx[, 1], "*", cex = 1.3)
  dev.off()
}
plot_heat("emoji", "node_emotions_emojis.png")
plot_heat("word",  "node_emotions_words.png")
