library(rmr2)
rmr.options(backend = "local")

train <- read.csv("data/processed/train.csv", stringsAsFactors = TRUE)
test  <- read.csv("data/processed/test.csv",  stringsAsFactors = TRUE)
for (col in names(test)) test[[col]] <- factor(test[[col]], levels = levels(train[[col]]))

attrs   <- setdiff(names(train), "income")
classes <- levels(train$income)

args <- commandArgs(trailingOnly = TRUE)
MAX_DEPTH <- if (length(args) >= 1) as.integer(args[1]) else 8
MIN_NODE  <- if (length(args) >= 2) as.integer(args[2]) else 50


entropy <- function(cnt) {
  p <- cnt[cnt > 0] / sum(cnt)
  -sum(p * log2(p))
}

# Affecte chaque ligne de df a un noeud de l'arbre (id negatif = valeur inconnue)
assign_nodes <- function(df, tree) {
  cur <- rep(1L, nrow(df))
  repeat {
    moved <- FALSE
    for (nd in tree) {
      if (!is.null(nd$split)) {
        rows <- which(cur == nd$id)
        if (length(rows) > 0) {
          nxt <- unname(nd$children[as.character(df[[nd$split]][rows])])
          cur[rows] <- ifelse(is.na(nxt), -nd$id, nxt)
          moved <- TRUE
        }
      }
    }
    if (!moved) break
  }
  cur
}

# Arbre : liste de noeuds, le noeud 1 est la racine
tree <- list()
tree[["1"]] <- list(id = 1L, depth = 0L, used = character(0), split = NULL,
                    children = NULL, label = NA, status = "open")
next_id <- 2L
nb_jobs <- 0

t_debut <- Sys.time()
train_dfs <- to.dfs(train)

repeat {
  open_ids <- as.integer(names(Filter(function(n) n$status == "open", tree)))
  if (length(open_ids) == 0) break

  # ---------- Un job MapReduce pour tout le niveau ----------
  job <- mapreduce(
    input = train_dfs,
    map = function(k, v) {
      cur  <- assign_nodes(v, tree)
      keep <- cur %in% open_ids
      if (!any(keep)) return(keyval("none", 0L))
      v   <- v[keep, , drop = FALSE]
      cur <- cur[keep]
      cls <- as.character(v$income)
      keys <- unlist(lapply(attrs, function(a)
        paste(cur, a, as.character(v[[a]]), cls, sep = "|")))
      tab <- table(keys)                       # comptage local (combiner)
      keyval(names(tab), as.integer(tab))
    },
    reduce = function(k, vv) keyval(k, sum(vv))
  )
  nb_jobs <- nb_jobs + 1

  # ---------- Driver : lecture des comptages ----------
  res <- from.dfs(job)
  ok  <- grepl("|", res$key, fixed = TRUE)
  parts <- do.call(rbind, strsplit(as.character(res$key[ok]), "|", fixed = TRUE))
  stats <- data.frame(node = as.integer(parts[, 1]), attr = parts[, 2],
                      value = parts[, 3], cls = parts[, 4],
                      n = as.numeric(res$val[ok]), stringsAsFactors = FALSE)

  for (id in open_ids) {
    nd <- tree[[as.character(id)]]
    s  <- stats[stats$node == id, ]

    # distribution des classes du noeud (via un attribut quelconque)
    a0  <- s[s$attr == attrs[1], ]
    cnt <- tapply(a0$n, factor(a0$cls, levels = classes), sum)
    cnt[is.na(cnt)] <- 0
    N <- sum(cnt)
    H <- entropy(cnt)
    nd$label <- classes[which.max(cnt)]

    cand <- setdiff(attrs, nd$used)
    if (N < MIN_NODE || H == 0 || nd$depth >= MAX_DEPTH || length(cand) == 0) {
      nd$status <- "leaf"; tree[[as.character(id)]] <- nd; next
    }

    # gain et gain ratio pour chaque attribut candidat
    evalue <- function(a) {
      sa  <- s[s$attr == a, ]
      tab <- xtabs(n ~ value + cls, data = sa)
      nv  <- rowSums(tab)
      gain <- H - sum(nv / N * apply(tab, 1, entropy))
      p  <- nv / N
      si <- -sum(p * log2(p))
      c(gain = gain, ratio = if (si > 0) gain / si else 0)
    }
    m <- sapply(cand, evalue)

    # Regle C4.5 : gain >= gain moyen, puis meilleur gain ratio
    if (max(m["gain", ]) < 1e-4) {
      nd$status <- "leaf"; tree[[as.character(id)]] <- nd; next
    }
    elig <- m["gain", ] >= mean(m["gain", ]) - 1e-12
    r    <- m["ratio", elig]
    best <- names(r)[which.max(r)]

    # creation des enfants (une branche par valeur)
    vals <- unique(s$value[s$attr == best])
    cids <- seq(next_id, length.out = length(vals))
    next_id <- next_id + length(vals)
    nd$split    <- best
    nd$children <- setNames(as.integer(cids), vals)
    nd$status   <- "internal"
    tree[[as.character(id)]] <- nd
    for (j in seq_along(vals)) {
      tree[[as.character(cids[j])]] <- list(
        id = as.integer(cids[j]), depth = nd$depth + 1L,
        used = c(nd$used, best), split = NULL, children = NULL,
        label = NA, status = "open")
    }
  }
  cat("Niveau termine | jobs MapReduce :", nb_jobs, "| noeuds :", length(tree), "\n")
}
temps <- as.numeric(difftime(Sys.time(), t_debut, units = "secs"))

# ---------- Evaluation sur le test ----------
labels <- vapply(tree, function(n) n$label, character(1))
leaf   <- assign_nodes(test, tree)
pred   <- factor(unname(labels[as.character(abs(leaf))]), levels = classes)
accuracy <- mean(pred == test$income)
conf <- table(Reel = test$income, Predit = pred)
nb_feuilles <- sum(vapply(tree, function(n) n$status == "leaf", logical(1)))

cat("\n=== C4.5 MapReduce (rmr2, backend local) ===\n")
cat("Attribut a la racine :", tree[["1"]]$split, "\n")
cat("Temps total (s) :", round(temps, 2), "\n")
cat("Nombre de jobs MapReduce :", nb_jobs, "\n")
cat("Accuracy sur test :", round(accuracy * 100, 2), "%\n")
cat("Matrice de confusion :\n"); print(conf)
cat("Nombre de feuilles :", nb_feuilles, "| Taille de l'arbre :", length(tree), "\n")



saveRDS(list(temps = temps, accuracy = accuracy, conf = conf,
             feuilles = nb_feuilles, taille = length(tree), jobs = nb_jobs),
        "results/resultat_mapreduce.rds")

# ---------- Comparaison avec la version classique ----------
if (file.exists("results/resultat_classique.rds")) {
  cl <- readRDS("results/resultat_classique.rds")
  cat("\n=== Comparaison ===\n")
  print(data.frame(
    Methode  = c("C4.5 classique (J48)", "C4.5 MapReduce (rmr2)"),
    Accuracy = round(c(cl$accuracy, accuracy) * 100, 2),
    Temps_s  = round(c(as.numeric(cl$temps), temps), 2)))
}