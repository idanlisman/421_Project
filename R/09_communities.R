# Step 9: communities.
# Finds groups of words and emojis that co-occur with each other more than with the rest of
# the network (Louvain modularity), then tests whether the tweets of each community carry a
# distinct emotion profile in the SemEval labels. Run after step 3.
#
# How:
#  - Louvain is run N_RUNS times with different random seeds (it is not deterministic). The
#    partition with the highest modularity is kept; stability = how similar the other runs are
#    to it (normalised mutual information, NMI: 1 = identical, 0 = unrelated).
#  - A tweet belongs to community C if it contains an emoji node of C (a tweet with emojis from
#    two communities counts for both). Population, base rates and the permutation test are the
#    same as in step 7: shuffle whole label rows, two-sided, BH correction, q < ALPHA.
# Note: Louvain treats the bipartite network as an ordinary graph (standard modularity). This is
# common practice, but the null model is not bipartite-specific; mention it as a limitation.
source("R/config.R")
library(igraph)
library(Matrix)

N_RUNS     <- 100    # Louvain runs with different seeds
RESOLUTION <- 1      # 1 = standard modularity; higher values give more, smaller communities
B_PERM     <- 5000   # permutations for the emotion tests
MIN_TWEETS <- 10     # test only communities whose emojis appear in at least this many tweets
ALPHA      <- 0.05

edges <- read.csv(file.path(proc_dir, "edges_word_emoji.csv"), fileEncoding = "UTF-8",
                  stringsAsFactors = FALSE)
posts <- readRDS(file.path(proc_dir, "posts_clean.rds"))
g <- graph_from_data_frame(edges, directed = FALSE)
V(g)$type <- V(g)$name %in% edges$emoji
w <- E(g)$weight

# ---- Louvain, repeated --------------------------------------------------------------
runs <- lapply(seq_len(N_RUNS), function(i) {
  set.seed(i)
  cluster_louvain(g, weights = w, resolution = RESOLUTION)
})
Q      <- sapply(runs, modularity)
best   <- runs[[which.max(Q)]]
nmi    <- sapply(runs, function(r) compare(r, best, method = "nmi"))
n_comm <- sapply(runs, length)

# Number communities 1, 2, ... from largest to smallest (by number of nodes)
m0   <- membership(best)
comm <- as.integer(factor(m0, levels = names(sort(table(m0), decreasing = TRUE))))
K    <- max(comm)

nodes <- data.frame(name = V(g)$name, type = ifelse(V(g)$type, "emoji", "word"),
                    community = comm, degree = degree(g), strength = strength(g),
                    stringsAsFactors = FALSE)
nodes <- nodes[order(nodes$community, nodes$type, -nodes$strength), ]
write.csv(nodes, file.path(res_dir, "community_nodes.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# Share of edge weight that stays inside communities
cw <- comm[match(edges$word, V(g)$name)]; ce <- comm[match(edges$emoji, V(g)$name)]
internal_share <- sum(edges$weight[cw == ce]) / sum(edges$weight)

# ---- Tweets per community and emotion tests ----------------------------------------------
emoji_comm <- setNames(comm[V(g)$type], V(g)$name[V(g)$type])
in_net <- posts$split == "train" &
  vapply(posts$emojis, function(e) any(e %in% names(emoji_comm)), logical(1))
net <- posts[in_net, ]
N <- nrow(net)
Y <- as.matrix(net[, emotion_cols]); storage.mode(Y) <- "double"
base <- colMeans(Y)
tc <- lapply(net$emojis, function(e) unique(unname(emoji_comm[e[e %in% names(emoji_comm)]])))
G <- sparseMatrix(i = rep(seq_along(tc), lengths(tc)), j = unlist(tc), x = 1,
                  dims = c(N, K), dimnames = list(NULL, paste0("C", seq_len(K))))
n_tw <- colSums(G)
test <- n_tw >= MIN_TWEETS
Gt <- G[, test, drop = FALSE]; nt <- n_tw[test]

counts  <- as.matrix(crossprod(Gt, Y))
obs     <- counts / nt
dev_obs <- abs(sweep(obs, 2, base))
exceed  <- matrix(0, nrow(obs), ncol(obs))
set.seed(421)
for (b in seq_len(B_PERM)) {
  Yp  <- Y[sample.int(N), , drop = FALSE]
  nul <- as.matrix(crossprod(Gt, Yp)) / nt
  exceed <- exceed + (abs(sweep(nul, 2, base)) >= dev_obs - 1e-12)
}
p <- (exceed + 1) / (B_PERM + 1)
res <- data.frame(community = rep(rownames(obs), times = ncol(obs)),
                  emotion = rep(colnames(obs), each = nrow(obs)),
                  n_tweets = rep(nt, times = ncol(obs)),
                  prevalence = as.vector(obs), base = rep(base, each = nrow(obs)),
                  p = as.vector(p), stringsAsFactors = FALSE)
res$diff <- res$prevalence - res$base
res$lift <- res$prevalence / res$base
res$q <- p.adjust(res$p, method = "BH")
res$significant <- res$q < ALPHA
res$direction <- ifelse(!res$significant, "", ifelse(res$diff > 0, "more", "less"))
write.csv(res, file.path(res_dir, "community_emotion_tests.csv"), row.names = FALSE,
          fileEncoding = "UTF-8")

# ---- Summary ------------------------------------------------------------------------
fmt <- function(x, d = 3) formatC(x, digits = d, format = "f")
describe <- function(k) {
  x <- nodes[nodes$community == k, ]
  e <- x[x$type == "emoji", ]; wd <- x[x$type == "word", ]
  r <- res[res$community == paste0("C", k) & res$significant, ]
  r <- r[order(-abs(r$diff)), ]
  sig <- if (nrow(r) == 0) "none" else
    paste0(r$emotion, " ", ifelse(r$diff > 0, "+", ""), round(100 * r$diff), " pts", collapse = ", ")
  c(paste0("C", k, ": ", nrow(wd), " words, ", nrow(e), " emojis, ", n_tw[k], " tweets",
           if (!test[k]) " (too few tweets to test)" else ""),
    paste0("    emojis: ", paste(head(e$name, 8), collapse = " ")),
    paste0("    words : ", paste(head(wd$name, 10), collapse = ", ")),
    paste0("    emotions vs base rate (significant): ", sig))
}
summary_lines <- c(
  paste("Louvain runs:", N_RUNS, "| resolution:", RESOLUTION),
  paste0("Best modularity Q = ", fmt(max(Q)), " (all runs: mean ", fmt(mean(Q)), ", min ",
         fmt(min(Q)), ")"),
  paste0("Communities in best run: ", K, " (all runs: ", min(n_comm), "-", max(n_comm), ")"),
  paste0("Stability: mean NMI of runs vs best = ", fmt(mean(nmi), 2),
         " (share of runs with NMI > 0.9: ", fmt(mean(nmi > 0.9), 2), ")"),
  paste0("Share of edge weight inside communities: ", fmt(internal_share, 2)),
  paste("Network tweets:", N, "| communities tested:", sum(test), "of", K,
        "| significant community x emotion results:", sum(res$significant), "of", nrow(res)),
  "",
  unlist(lapply(seq_len(K), describe))
)
writeLines(summary_lines, file.path(res_dir, "communities_summary.txt"), useBytes = TRUE)
cat(summary_lines, sep = "\n")

# ---- Figures ------------------------------------------------------------------------
open_dev <- function(file, w, h) {
  path <- file.path(fig_dir, file)
  if (requireNamespace("ragg", quietly = TRUE)) {
    ragg::agg_png(path, width = w, height = h, units = "in", res = 200)
  } else png(path, width = w, height = h, units = "in", res = 200)
}

# 1. Heatmap: community x emotion, difference from base rate (percentage points)
if (sum(test) > 0) {
  M <- 100 * (obs - matrix(base, nrow(obs), ncol(obs), byrow = TRUE))
  S <- matrix(res$significant, nrow(obs), ncol(obs))          # same order as obs
  lab <- sapply(rownames(M), function(cc) {
    k <- as.integer(sub("C", "", cc))
    paste(cc, paste(head(nodes$name[nodes$community == k & nodes$type == "emoji"], 3), collapse = ""))
  })
  M <- M[nrow(M):1, , drop = FALSE]; S <- S[nrow(S):1, , drop = FALSE]; lab <- rev(lab)
  lim <- max(abs(M)); brk <- seq(-lim, lim, length.out = 22)
  pal <- colorRampPalette(c("#2166AC", "white", "#B2182B"))(21)
  open_dev("community_emotions.png", 8, 2.2 + 0.45 * nrow(M))
  par(mar = c(7, 9, 4, 1))
  image(seq_len(ncol(M)), seq_len(nrow(M)), t(M), col = pal, breaks = brk, axes = FALSE,
        xlab = "", ylab = "",
        main = paste0("Communities: % of their tweets with each label minus the base rate\n",
                      "(red = more often, blue = less often; * = significant, q < ", ALPHA, ")"))
  axis(1, at = seq_len(ncol(M)), labels = colnames(M), las = 2, tick = FALSE)
  axis(2, at = seq_len(nrow(M)), labels = lab, las = 1, tick = FALSE, cex.axis = 1.1)
  idx <- which(S, arr.ind = TRUE)
  if (nrow(idx) > 0) text(idx[, 2], idx[, 1], "*", cex = 1.4)
  dev.off()
}

# 2. Network coloured by community (emojis = squares sized by degree; top emojis labelled)
pal_c <- c("#1B9E77", "#D95F02", "#7570B3", "#E7298A", "#66A61E", "#E6AB02",
           "#A6761D", "#1F78B4", "#B2DF8A", "#FB9A99")
vcol <- ifelse(comm <= length(pal_c), pal_c[pmin(comm, length(pal_c))], "grey70")
is_e <- V(g)$type
lab_nodes <- unlist(lapply(seq_len(K), function(k)
  head(nodes$name[nodes$community == k & nodes$type == "emoji"], 3)))
set.seed(421)
lay <- layout_with_fr(g, weights = w)
open_dev("communities_network.png", 12, 12)
par(mar = c(1, 1, 3, 1))
plot(g, layout = lay, vertex.color = vcol, vertex.frame.color = NA,
     vertex.shape = ifelse(is_e, "square", "circle"),
     vertex.size = ifelse(is_e, 2 + 0.8 * sqrt(degree(g)), 1.8),
     vertex.label = ifelse(V(g)$name %in% lab_nodes, V(g)$name, NA),
     vertex.label.cex = 1.6, vertex.label.dist = 0.9, vertex.label.color = "black",
     edge.width = 0.3, edge.color = adjustcolor("grey40", 0.2),
     main = paste0("Word-emoji network coloured by Louvain community (", K,
                   " communities, Q = ", fmt(max(Q), 2), "); squares = emojis"))
dev.off()
