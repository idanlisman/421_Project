# Step 12 (RQ4): how well do the emotion connections of the emojis in a post predict the
# emotions annotators gave that post?
#
# 1. Emotion-association network (TRAIN tweets only): a bipartite network linking each emoji
#    node to the 11 emotions. Edge weight = share of the emoji's train tweets with that label,
#    smoothed towards the base rate so that rare emojis do not get extreme values:
#        p(e, k) = (tweets with e labelled k + ALPHA * base_k) / (tweets with e + ALPHA)
# 2. Predictors - a post's score for emotion k is the average over the emoji nodes in the post of:
#      network   : p(e, k) from the emotion-association network
#      community : the same profile, computed for the emoji's community (step 9) instead
#      EmoTag    : the emoji's EmoTag lexicon score (8 emotions only; not trained on our data)
#      base rate : the train base rate of k for every post (no information; reference)
# 3. Evaluation on held-out tweets containing at least one emoji node:
#      - AUC per emotion on TEST (0.5 = no better than chance, 1 = perfect ranking)
#      - yes/no predictions: per-emotion threshold chosen on DEV (max F1), evaluated on TEST
#        with micro-F1, macro-F1 and Jaccard accuracy (the SemEval E-c measure)
#      - bootstrap 95% confidence intervals (resampling test posts) for macro-AUC
# Run after step 9 (needs node_table.csv, community_nodes.csv, emoji_emotions.csv).
source("R/config.R")
library(Matrix)
library(igraph)

ALPHA_SMOOTH  <- 5      # smoothing strength (in "pseudo-tweets")
N_BOOT        <- 1000   # bootstrap resamples for confidence intervals
MIN_LIFT_EDGE <- 1.5    # figure/edge list: show emoji-emotion links with p >= 1.5 x base rate
MIN_EDGE_N    <- 10     # ... for emojis in at least this many train tweets

posts <- readRDS(file.path(proc_dir, "posts_clean.rds"))
nodes <- read.csv(file.path(res_dir, "node_table.csv"), fileEncoding = "UTF-8", stringsAsFactors = FALSE)
cn    <- read.csv(file.path(res_dir, "community_nodes.csv"), fileEncoding = "UTF-8", stringsAsFactors = FALSE)
tag   <- read.csv(file.path(res_dir, "emoji_emotions.csv"), fileEncoding = "UTF-8", stringsAsFactors = FALSE)
emoji_nodes <- nodes$name[nodes$type == "emoji"]
emoji_comm  <- setNames(cn$community[cn$type == "emoji"], cn$name[cn$type == "emoji"])
K_EMO <- length(emotion_cols)

# ---- Posts: keep only emoji NODES (vocabulary learned from train) --------------------
posts$em <- lapply(posts$emojis, function(e) unique(e[e %in% emoji_nodes]))
has <- lengths(posts$em) > 0
tr <- posts[posts$split == "train" & has, ]
dv <- posts[posts$split == "dev"   & has, ]
te <- posts[posts$split == "test"  & has, ]
lab <- function(d) { y <- as.matrix(d[, emotion_cols]); storage.mode(y) <- "double"; y }
Ytr <- lab(tr); Ydv <- lab(dv); Yte <- lab(te)
base <- colMeans(Ytr)

# ---- 1. Emotion-association network (train) -------------------------------------------
smooth_profile <- function(G, Y) {
  cnt <- as.matrix(crossprod(G, Y)); n <- colSums(G)
  (cnt + ALPHA_SMOOTH * matrix(base, nrow(cnt), ncol(cnt), byrow = TRUE)) / (n + ALPHA_SMOOTH)
}
Gtr <- sparseMatrix(i = rep(seq_along(tr$em), lengths(tr$em)),
                    j = match(unlist(tr$em), emoji_nodes), x = 1,
                    dims = c(nrow(tr), length(emoji_nodes)))
P_emoji <- smooth_profile(Gtr, Ytr); dimnames(P_emoji) <- list(emoji_nodes, emotion_cols)
n_emoji <- setNames(colSums(Gtr), emoji_nodes)

K_COM <- max(emoji_comm)
comm_sets <- function(d) lapply(d$em, function(e) unique(unname(emoji_comm[e])))
ctr <- comm_sets(tr)
Ctr <- sparseMatrix(i = rep(seq_along(ctr), lengths(ctr)), j = unlist(ctr), x = 1,
                    dims = c(nrow(tr), K_COM))
P_comm <- smooth_profile(Ctr, Ytr); dimnames(P_comm) <- list(paste0("C", seq_len(K_COM)), emotion_cols)

lift <- sweep(P_emoji, 2, base, "/")
edge_list <- data.frame(emoji = rep(emoji_nodes, times = K_EMO),
                        emotion = rep(emotion_cols, each = length(emoji_nodes)),
                        n_train_tweets = rep(n_emoji, times = K_EMO),
                        weight = as.vector(P_emoji), lift = as.vector(lift),
                        stringsAsFactors = FALSE)
edge_list <- edge_list[order(edge_list$emoji, -edge_list$weight), ]
write.csv(edge_list, file.path(res_dir, "emotion_association_network.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# ---- 2. Predictors ----------------------------------------------------------------
avg_rows <- function(sets, P) t(vapply(sets, function(r) colMeans(P[r, , drop = FALSE]), numeric(ncol(P))))
T8 <- as.matrix(tag[, emotag_emotions]); rownames(T8) <- tag$emoji
emotag_scores <- function(d) {
  S <- matrix(NA_real_, nrow(d), K_EMO, dimnames = list(NULL, emotion_cols))
  for (i in seq_len(nrow(d))) {
    e <- d$em[[i]][d$em[[i]] %in% rownames(T8)]
    if (length(e) > 0) S[i, emotag_emotions] <- colMeans(T8[e, , drop = FALSE])
  }
  S
}
predictors <- function(d) {
  em <- emotag_scores(d)
  covered <- !is.na(em[, emotag_emotions[1]])
  for (k in emotag_emotions) em[!covered, k] <- mean(em[covered, k])  # uninformative fill
  list(network   = avg_rows(d$em, P_emoji),
       community = avg_rows(lapply(comm_sets(d), function(c) paste0("C", c)), P_comm),
       EmoTag    = em,
       base_rate = matrix(base, nrow(d), K_EMO, byrow = TRUE, dimnames = list(NULL, emotion_cols)),
       coverage  = mean(covered))
}
S_dv <- predictors(dv); S_te <- predictors(te)
scorers <- c("network", "community", "EmoTag", "base_rate")
E8 <- emotag_emotions                       # 8 emotions shared with the lexicon

# ---- 3. Evaluation ---------------------------------------------------------------
auc <- function(s, y) {
  n1 <- sum(y); n0 <- length(y) - n1
  if (n1 == 0 || n0 == 0) return(NA_real_)
  r <- rank(s); (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
f1 <- function(p, y) { tp <- sum(p & y == 1); d <- sum(p) + sum(y); if (d == 0) 1 else 2 * tp / d }
best_thr <- function(s, y) {
  cand <- c(-Inf, sort(unique(s)))
  cand[which.max(sapply(cand, function(t) f1(s > t, y)))]
}
thresholded <- function(sc, emos) {
  P <- sapply(emos, function(k) S_te[[sc]][, k] > best_thr(S_dv[[sc]][, k], Ydv[, k]))
  Y <- Yte[, emos, drop = FALSE] == 1
  jac <- ifelse(rowSums(P | Y) == 0, 1, rowSums(P & Y) / pmax(1, rowSums(P | Y)))
  c(micro_F1 = 2 * sum(P & Y) / (sum(P) + sum(Y)),
    macro_F1 = mean(sapply(seq_along(emos), function(j) f1(P[, j], Y[, j]))),
    jaccard  = mean(jac))
}
auc_tab <- sapply(scorers, function(sc) sapply(emotion_cols, function(k)
  if (sc == "EmoTag" && !(k %in% E8)) NA_real_ else auc(S_te[[sc]][, k], Yte[, k])))
summ <- data.frame(
  predictor   = scorers,
  macro_AUC_8  = colMeans(auc_tab[E8, ], na.rm = TRUE),
  macro_AUC_11 = ifelse(scorers == "EmoTag", NA, colMeans(auc_tab, na.rm = TRUE)),
  t(sapply(scorers, function(sc) thresholded(sc, E8))),
  stringsAsFactors = FALSE)
names(summ)[4:6] <- paste0(c("micro_F1", "macro_F1", "jaccard"), "_8")
t11 <- t(sapply(scorers, function(sc) if (sc == "EmoTag") c(NA, NA, NA) else thresholded(sc, emotion_cols)))
summ$micro_F1_11 <- t11[, 1]; summ$macro_F1_11 <- t11[, 2]; summ$jaccard_11 <- t11[, 3]
write.csv(summ, file.path(res_dir, "prediction_summary.csv"), row.names = FALSE)
write.csv(data.frame(emotion = emotion_cols, test_base_rate = colMeans(Yte), round(auc_tab, 3)),
          file.path(res_dir, "prediction_auc_by_emotion.csv"), row.names = FALSE)

# Bootstrap: macro-AUC over the 8 shared emotions, resampling test posts
set.seed(421)
boot <- t(replicate(N_BOOT, {
  i <- sample.int(nrow(te), replace = TRUE)
  sapply(c("network", "community", "EmoTag"), function(sc)
    mean(sapply(E8, function(k) auc(S_te[[sc]][i, k], Yte[i, k])), na.rm = TRUE))
}))
ci <- function(x) paste0("[", formatC(quantile(x, .025), digits = 3, format = "f"), ", ",
                         formatC(quantile(x, .975), digits = 3, format = "f"), "]")

# ---- Summary ---------------------------------------------------------------------
fmt <- function(x, d = 3) formatC(x, digits = d, format = "f")
summary_lines <- c(
  paste("Emotion-association network: ", length(emoji_nodes), "emojis x", K_EMO,
        "emotions, learned from", nrow(tr), "train tweets (smoothing", ALPHA_SMOOTH, ")"),
  paste("Held-out tweets with an emoji node: dev", nrow(dv), "| test", nrow(te),
        "| test tweets with an EmoTag-covered emoji:", fmt(100 * S_te$coverage, 1), "%"),
  "",
  "TEST results (thresholds chosen on dev):",
  sprintf("  %-10s macro-AUC(8) %s  macro-AUC(11) %s | 8 emotions: micro-F1 %s, Jaccard %s | 11 emotions: micro-F1 %s, Jaccard %s",
          summ$predictor, fmt(summ$macro_AUC_8), fmt(summ$macro_AUC_11),
          fmt(summ$micro_F1_8), fmt(summ$jaccard_8), fmt(summ$micro_F1_11), fmt(summ$jaccard_11)),
  "",
  "Bootstrap 95% CI, macro-AUC over the 8 shared emotions:",
  paste0("  ", colnames(boot), ": ", sapply(colnames(boot), function(sc) ci(boot[, sc]))),
  paste0("  network - EmoTag: ", ci(boot[, "network"] - boot[, "EmoTag"])),
  paste0("  network - community: ", ci(boot[, "network"] - boot[, "community"])),
  "",
  "AUC per emotion on TEST (base rate = share of test tweets with the label):",
  sprintf("  %-13s base %s | network %s | community %s | EmoTag %s", emotion_cols,
          fmt(colMeans(Yte), 2), fmt(auc_tab[, "network"]), fmt(auc_tab[, "community"]),
          fmt(auc_tab[, "EmoTag"]))
)
writeLines(summary_lines, file.path(res_dir, "prediction_summary.txt"), useBytes = TRUE)
cat(summary_lines, sep = "\n")

# ---- Figure: the emotion-association network -----------------------------------------
fig_e <- edge_list[edge_list$lift >= MIN_LIFT_EDGE & edge_list$n_train_tweets >= MIN_EDGE_N, ]
if (nrow(fig_e) > 0) {
  em_v <- names(sort(n_emoji[unique(fig_e$emoji)], decreasing = TRUE))
  ek_v <- emotion_cols[emotion_cols %in% fig_e$emotion]
  H <- graph_from_data_frame(fig_e[, c("emoji", "emotion", "lift")], directed = FALSE,
                             vertices = data.frame(name = c(em_v, ek_v)))
  lay <- cbind(c(rep(0, length(em_v)), rep(1, length(ek_v))),
               c(rev(seq_along(em_v)) / length(em_v), rev(seq_along(ek_v)) / length(ek_v)))
  cols <- c(emotion_colors, love = "#E7298A", optimism = "#66A61E", pessimism = "#666666")
  ecol <- adjustcolor(cols[fig_e$emotion], 0.7)
  path <- file.path(fig_dir, "emotion_association_network.png")
  if (requireNamespace("ragg", quietly = TRUE)) {
    ragg::agg_png(path, width = 8, height = 10, units = "in", res = 200)
  } else png(path, width = 8, height = 10, units = "in", res = 200)
  par(mar = c(1, 1, 4, 1))
  plot(H, layout = lay, vertex.shape = "none",
       vertex.label = V(H)$name, vertex.label.cex = ifelse(V(H)$name %in% em_v, 1.6, 1.1),
       vertex.label.color = "black", edge.color = ecol,
       edge.width = 1 + 2.5 * (E(H)$lift - 1),
       main = paste0("Emotion-association network (train): emoji -> emotion links\n",
                     "shown where the emotion is >= ", MIN_LIFT_EDGE,
                     "x the base rate; width = how many times the base rate"))
  dev.off()
}
