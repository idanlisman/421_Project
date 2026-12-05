# Step 11: robustness - do the main results hold in the other two networks?
#   main       : NRC words only, emojis in >= 3 train tweets (the version the report uses)
#   all_words  : every frequent word, not only NRC emotion words
#   emoji_min5 : emojis must be in >= 5 train tweets
# Compares steps 7-10 across the runs. Needs all three runs, so run source("run.R") first
# (run.R calls this script at the end). Output: results/robustness/robustness_summary.txt
source("R/config.R")    # for emotion_cols
library(igraph)

RUNS     <- c("main", "all_words", "emoji_min5")
VARIANTS <- setdiff(RUNS, "main")
KEY_EMOTIONS <- c("anger", "disgust", "fear", "joy", "love", "sadness")
out_dir <- file.path("results", "robustness")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

rd <- function(run, f) {
  p <- file.path("results", run, f)
  if (!file.exists(p)) stop("Missing ", p, " - run source('run.R') first")
  d <- read.csv(p, fileEncoding = "UTF-8", stringsAsFactors = FALSE)
  for (cc in names(d)) if (is.character(d[[cc]])) d[[cc]][is.na(d[[cc]])] <- ""
  d
}
fmt <- function(x, d = 2) ifelse(is.na(x), "NA", formatC(x, digits = d, format = "f"))

# ---- A. Network size -------------------------------------------------------------------
size_line <- function(r) {
  cc <- rd(r, "centrality.csv"); w <- cc[cc$type == "word", ]; e <- cc[cc$type == "emoji", ]
  sprintf("  %-10s words %4d | emojis %3d | edges %5d | avg degree words %.2f, emojis %.2f",
          r, nrow(w), nrow(e), sum(w$degree), mean(w$degree), mean(e$degree))
}

# ---- B. Step 7: node emotion tests --------------------------------------------------------
cmp_nodes <- function(v, type_sel) {
  a <- rd("main", "node_emotion_tests.csv"); b <- rd(v, "node_emotion_tests.csv")
  a <- a[a$type == type_sel, ]; b <- b[b$type == type_sel, ]
  ka <- paste(a$node, a$emotion); kb <- paste(b$node, b$emotion)
  s <- intersect(ka, kb)
  if (length(s) == 0) return(sprintf("  %s vs main (%ss): no shared tests", v, type_sel))
  A <- a[match(s, ka), ]; B <- b[match(s, kb), ]
  sigA <- A$direction != ""
  same <- sigA & A$direction == B$direction
  sprintf(paste0("  %s vs main (%ss): %d shared tests (%d nodes); of %d significant in main, ",
                 "%d (%s%%) also significant in the same direction; correlation of differences r = %s"),
          v, type_sel, length(s), length(unique(A$node)), sum(sigA), sum(same),
          fmt(100 * sum(same) / max(1, sum(sigA)), 0), fmt(cor(A$diff, B$diff)))
}
top_emojis_line <- function(r) {
  t <- rd(r, "node_emotion_tests.csv"); t <- t[t$type == "emoji" & t$direction == "more", ]
  paste0("  ", sprintf("%-10s", r), " ", paste(sapply(KEY_EMOTIONS, function(e) {
    x <- t[t$emotion == e, ]; x <- head(x[order(-x$diff), ], 3)
    paste0(e, ": ", if (nrow(x) == 0) "-" else paste(x$node, collapse = ""))
  }), collapse = " | "))
}

# ---- C. Step 8: centrality ---------------------------------------------------------------
cmp_cent <- function(v) {
  a <- rd("main", "centrality.csv"); b <- rd(v, "centrality.csv")
  a <- a[a$type == "emoji", ]; b <- b[b$type == "emoji", ]
  s <- intersect(a$name, b$name)
  ta <- head(a$name[order(-a$degree)], 10); tb <- head(b$name[order(-b$degree)], 10)
  sprintf(paste0("  %s vs main: %d of the top-10 emojis by degree shared; Spearman over %d shared emojis: ",
                 "degree %s, betweenness %s; highest betweenness: %s (main) vs %s"),
          v, length(intersect(ta, tb)), length(s),
          fmt(cor(a$degree[match(s, a$name)], b$degree[match(s, b$name)], method = "spearman")),
          fmt(cor(a$betweenness[match(s, a$name)], b$betweenness[match(s, b$name)], method = "spearman")),
          a$name[which.max(a$betweenness)], b$name[which.max(b$betweenness)])
}

# ---- D. Step 9: communities --------------------------------------------------------------
comm_header <- function(r) {
  x <- readLines(file.path("results", r, "communities_summary.txt"), encoding = "UTF-8")
  paste0("  ", sprintf("%-10s", r), " ", paste(trimws(x[2:4]), collapse = " | "))
}
cmp_comm <- function(v) {
  a <- rd("main", "community_nodes.csv"); b <- rd(v, "community_nodes.csv")
  ae <- a[a$type == "emoji", ]; be <- b[b$type == "emoji", ]; s <- intersect(ae$name, be$name)
  ma <- ae$community[match(s, ae$name)]; mb <- be$community[match(s, be$name)]
  sprintf("  %s vs main: emoji community membership agreement over %d shared emojis: NMI %s, adjusted Rand %s",
          v, length(s), fmt(compare(ma, mb, method = "nmi")), fmt(compare(ma, mb, method = "adjusted.rand")))
}
emotion_groups <- function(r) {
  t <- rd(r, "community_emotion_tests.csv"); nd <- rd(r, "community_nodes.csv")
  paste0("  ", sprintf("%-10s", r), " ", paste(sapply(KEY_EMOTIONS, function(e) {
    x <- t[t$emotion == e & t$direction == "more", ]
    if (nrow(x) == 0) return(paste0(e, ": -"))
    k <- as.integer(sub("C", "", x$community[which.max(x$diff)]))
    paste0(e, ": ", paste(head(nd$name[nd$community == k & nd$type == "emoji"], 4), collapse = ""),
           " (+", round(100 * max(x$diff)), ")")
  }), collapse = " | "))
}

# ---- E. Step 10: PMI pairs ----------------------------------------------------------------
cmp_pmi <- function(v) {
  a <- rd("main", "pairs_pmi.csv"); b <- rd(v, "pairs_pmi.csv")
  ka <- paste(a$word, a$emoji); kb <- paste(b$word, b$emoji)
  sa <- ka[a$significant %in% TRUE]; sb <- kb[b$significant %in% TRUE]
  st <- intersect(ka[a$tested %in% TRUE], kb[b$tested %in% TRUE])
  sprintf(paste0("  %s vs main: significant pairs %d (main) vs %d; %d of main's significant pairs (%s%%) ",
                 "also significant; PMI correlation over %d pairs tested in both: r = %s"),
          v, length(sa), length(sb), length(intersect(sa, sb)),
          fmt(100 * length(intersect(sa, sb)) / max(1, length(sa)), 0), length(st),
          fmt(if (length(st) > 2) cor(a$pmi[match(st, ka)], b$pmi[match(st, kb)]) else NA))
}

summary_lines <- c(
  "A. Network size", sapply(RUNS, size_line), "",
  "B. Step 7 - emoji/word emotion associations",
  sapply(VARIANTS, cmp_nodes, type_sel = "emoji"), sapply(VARIANTS, cmp_nodes, type_sel = "word"),
  "  Top significant emojis per emotion:", sapply(RUNS, top_emojis_line), "",
  "C. Step 8 - centrality", sapply(VARIANTS, cmp_cent), "",
  "D. Step 9 - communities", sapply(RUNS, comm_header), sapply(VARIANTS, cmp_comm),
  "  Community most over-represented for each emotion (its top emojis, +pts vs base rate):",
  sapply(RUNS, emotion_groups), "",
  "E. Step 10 - PMI word-emoji pairs", sapply(VARIANTS, cmp_pmi)
)
writeLines(summary_lines, file.path(out_dir, "robustness_summary.txt"), useBytes = TRUE)
cat(summary_lines, sep = "\n")
