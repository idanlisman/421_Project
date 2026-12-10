# Word–Emoji Networks to Identify Emotions in Social Media Posts

**COSC 421 – Network Science, Research Paper**
Idan Lisman (50794437) & Ben Loewen (77875938)

This repository contains the R code, data and results for our study of how words and
emojis are linked in tweets, and how the structure of that network relates to the emotions
people perceived in those tweets. We build a weighted bipartite **word–emoji network** from
the SemEval-2018 Task 1 (E-c) training tweets, analyse its communities, word–emoji
associations and central nodes, compare them with the tweets' emotion labels, and use a
second **emotion-association network** (emoji → emotion) to predict the emotions of held-out
tweets.

## Research questions

1. Do communities in the word–emoji network differ in the emotion labels of the posts that contain their members?
2. Which word–emoji pairs co-occur more than their individual frequencies predict, and what emotion profiles do posts containing those pairs have?
3. Which words and emojis are most central, is that centrality more than frequency, and are central nodes over-represented in particular emotions?
4. How well do the emotion connections of the emojis in a post, in the emotion-association network, identify the emotion expressed in that post?

## How to reproduce the results

**Requirements:** R (version 4.x) and the packages below. `Matrix` is included with R.

```r
install.packages(c("stringi", "dplyr", "igraph", "stopwords", "ragg"))
```

`ragg` is only needed so that emojis are drawn correctly in the figures.

**Run everything:**

1. Open `421_Project.Rproj` in RStudio (this sets the working directory to the repository root).
2. Run:

```r
source("run.R")
```

This runs the full pipeline (steps 1–10 and 12) for the main network and the two robustness
networks, then compares them (step 11). It takes a few minutes. Random seeds are fixed, so the
results are reproduced exactly. Existing files in `results/`, `figures/` and `data/processed/`
are overwritten.

**Run a single step** on the main network (after the earlier steps have been run once):

```r
source("R/09_communities.R")
```

## Pipeline

| Step | Script | What it does | Main outputs (`results/<run>/`, `figures/<run>/`) |
|---|---|---|---|
| – | `R/config.R`, `R/emoji.R`, `R/nrc.R` | Settings, emoji extraction (whole Unicode grapheme clusters), NRC lexicon loader | – |
| 1 | `R/01_load_data.R` | Reads the train, dev and test files | `data_summary.txt` |
| 2 | `R/02_preprocess.R` | Cleans text, extracts words and emojis, applies the vocabulary filters | `vocabulary_words.csv`, `vocabulary_emojis.csv` |
| 3 | `R/03_build_network.R` | Builds the word–emoji network from the training tweets | `network_summary.txt`, `node_table.csv`, `data/processed/<run>/edges_word_emoji.csv` |
| 4 | `R/04_emoji_emotions.R` | Assigns EmoTag (and manually coded) emotions to emoji nodes | `emoji_nodes_with_emotion.csv` |
| 5 | `R/05_word_emotions.R` | Assigns NRC emotions to word nodes | `word_nodes_with_emotion.csv` |
| 6 | `R/06_plots.R` | Descriptive network figures | `words_top.png`, `emojis_top.png`, `network_*.png` |
| 7 | `R/07_node_emotions.R` | Emotion over-representation of each node (permutation tests, BH correction); lexicon agreement (RQ3) | `node_emotion_tests.csv`, `node_emotion_summary.txt`, `node_emotions_*.png` |
| 8 | `R/08_centrality.R` | Degree, strength, betweenness, closeness, eigenvector; centrality vs frequency (RQ3) | `centrality.csv`, `centrality_summary.txt`, `degree_vs_frequency.png` |
| 9 | `R/09_communities.R` | Louvain communities (100 runs) and their emotion profiles (RQ1) | `community_nodes.csv`, `community_emotion_tests.csv`, `communities_summary.txt`, `community_emotions.png`, `communities_network.png` |
| 10 | `R/10_pmi.R` | PMI and Fisher exact tests for word–emoji pairs (RQ2) | `pairs_pmi.csv`, `pmi_summary.txt`, `pmi_vs_count.png` |
| 12 | `R/12_prediction.R` | Emotion-association network; prediction of held-out tweets, evaluated on the test split (RQ4) | `emotion_association_network.csv`, `prediction_summary.txt`, `prediction_auc_by_emotion.csv`, `emotion_association_network.png` |
| 11 | `R/11_robustness.R` | Compares steps 7–10 across the three network versions | `results/robustness/robustness_summary.txt` |

## Network versions

`run.R` builds three versions of the network. The report's main results use `main`; the other
two are robustness checks.

| Run | Words | Emojis | Purpose |
|---|---|---|---|
| `main` | NRC emotion words in ≥ 5 training tweets | in ≥ 3 training tweets | Main analysis |
| `all_words` | all words in ≥ 5 training tweets | in ≥ 3 training tweets | Does the NRC lexicon filter change the results? |
| `emoji_min5` | NRC emotion words in ≥ 5 training tweets | in ≥ 5 training tweets | Do rare emojis change the results? |

## Key settings

| Setting | Value | Where |
|---|---|---|
| Minimum training tweets per word / emoji | 5 / 3 | `R/config.R` |
| Minimum word length | 3 letters | `R/config.R` |
| Words restricted to NRC emotion words | yes (`main`) | `R/config.R`, set per run in `run.R` |
| Permutations per test | 5,000 | steps 7 and 9 |
| Minimum tweets for a node or community to be tested | 10 | steps 7 and 9 |
| Multiple-testing correction | Benjamini–Hochberg, q < 0.05 | steps 7, 9, 10 |
| Louvain runs (resolution) | 100 (1) | step 9 |
| Minimum co-occurring tweets for a pair to be tested | 3 | step 10 |
| Smoothing of emoji–emotion weights | 5 pseudo-tweets at the base rate | step 12 |
| Bootstrap resamples | 1,000 | step 12 |

The network is built from the **training split only**; the dev split is used to choose
prediction thresholds and the test split to evaluate prediction (step 12).

## Repository structure

```
run.R                   runs the whole pipeline
421_Project.Rproj       RStudio project (open this first)
R/                      one script per step (see Pipeline)
data/
  posts/                SemEval-2018 Task 1 E-c tweets (train, dev, test-gold) - input to the pipeline
  nrc/                  NRC Word-Emotion Association Lexicon v0.92 (word level)
  emotag/               EmoTag1200 emoji scores, and our manual codes for 4 emojis missing from EmoTag
  processed/<run>/      intermediate files written by the pipeline
results/<run>/          tables and text summaries for each network version
results/robustness/     comparison of the three versions
figures/<run>/          figures for each network version
```

## Data sources and licences

- **SemEval-2018 Task 1: Affect in Tweets (English E-c).** Mohammad, S., Bravo-Marquez, F.,
  Salameh, M., & Kiritchenko, S. (2018). *Proceedings of the 12th International Workshop on
  Semantic Evaluation*, 1–17. https://doi.org/10.18653/v1/S18-1001. Made freely available by
  the task organisers for research. The tweets contain usernames and are included here for
  course replication only.
- **NRC Word-Emotion Association Lexicon (EmoLex) v0.92.** Mohammad, S. M., & Turney, P. D.
  (2013). *Computational Intelligence*, 29(3), 436–465. Free for research use; included here
  for replication as required by the course. For any other use, please obtain it from the
  official page: https://saifmohammad.com/WebPages/NRC-Emotion-Lexicon.htm
- **EmoTag1200.** Shoeb, A. A. M., & de Melo, G. (2020). *Proceedings of EMNLP 2020*,
  8957–8967. https://doi.org/10.18653/v1/2020.emnlp-main.720. Data from
  https://github.com/abushoeb/EmoTag (MIT licence).
- `data/emotag/manual_emoji_emotions.csv` contains our own emotion codes for 🙄, 🙃, 🤗 and 🤔.

## Note

All results describe associations in observational data (co-occurrence in tweets and
annotators' perceived emotions); they should not be read as causal effects.
