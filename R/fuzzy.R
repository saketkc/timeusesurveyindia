# Spelling-tolerant search of the indicator catalogue

.tus_fuzzy_tokenize <- function(s) {
  toks <- unique(strsplit(gsub("[^a-z0-9]+", " ", tolower(s)), " +")[[1]])
  toks[nzchar(toks)]
}

.tus_fuzzy_jw <- function(s1, s2, p = 0.1) {
  n1 <- nchar(s1)
  n2 <- nchar(s2)
  if (n1 == 0L && n2 == 0L) return(1.0)
  if (n1 == 0L || n2 == 0L) return(0.0)
  if (identical(s1, s2)) return(1.0)
  c1 <- strsplit(s1, "", fixed = TRUE)[[1]]
  c2 <- strsplit(s2, "", fixed = TRUE)[[1]]
  win <- max(0L, floor(max(n1, n2) / 2) - 1L)
  m1 <- logical(n1)
  m2 <- logical(n2)
  matches <- 0L
  for (i in seq_len(n1)) {
    lo <- max(1L, i - win)
    hi <- min(n2, i + win)
    if (lo > hi) next
    for (j in lo:hi) {
      if (!m2[j] && c1[i] == c2[j]) {
        m1[i] <- TRUE
        m2[j] <- TRUE
        matches <- matches + 1L
        break
      }
    }
  }
  if (matches == 0L) return(0.0)
  trans <- sum(c1[m1] != c2[m2]) / 2
  jaro <- (matches / n1 + matches / n2 + (matches - trans) / matches) / 3
  pref <- 0L
  for (k in seq_len(min(4L, n1, n2))) {
    if (c1[k] == c2[k]) pref <- pref + 1L else break
  }
  jaro + pref * p * (1 - jaro)
}

.tus_fuzzy_osa <- function(s1, s2) {
  n1 <- nchar(s1)
  n2 <- nchar(s2)
  if (n1 == 0L && n2 == 0L) return(1.0)
  if (n1 == 0L || n2 == 0L) return(0.0)
  if (identical(s1, s2)) return(1.0)
  c1 <- strsplit(s1, "", fixed = TRUE)[[1]]
  c2 <- strsplit(s2, "", fixed = TRUE)[[1]]
  d <- matrix(0L, nrow = n1 + 1L, ncol = n2 + 1L)
  d[, 1L] <- 0:n1
  d[1L, ] <- 0:n2
  for (i in seq_len(n1)) {
    for (j in seq_len(n2)) {
      cost <- if (c1[i] == c2[j]) 0L else 1L
      val <- min(d[i, j + 1L] + 1L, d[i + 1L, j] + 1L, d[i, j] + cost)
      if (i > 1L && j > 1L && c1[i] == c2[j - 1L] && c1[i - 1L] == c2[j]) {
        val <- min(val, d[i - 1L, j - 1L] + 1L)
      }
      d[i + 1L, j + 1L] <- val
    }
  }
  1.0 - d[n1 + 1L, n2 + 1L] / max(n1, n2)
}

.tus_fuzzy_token_sim <- function(a, b) {
  if (identical(a, b)) return(1.0)
  na <- nchar(a)
  nb <- nchar(b)
  if (na >= 4L && nb >= na && startsWith(b, a)) return(0.95)
  if (nb >= 4L && na > nb && nb / na >= 0.7 && startsWith(a, b)) return(0.92)
  if (min(na, nb) / max(na, nb) < 0.45) return(0.0)
  0.5 * .tus_fuzzy_jw(a, b) + 0.5 * .tus_fuzzy_osa(a, b)
}

.tus_fuzzy_score <- function(query, names_vec, labels_vec, topics_vec) {
  n <- length(names_vec)
  q <- tolower(trimws(query))
  q_toks <- .tus_fuzzy_tokenize(q)
  if (!n || !length(q_toks)) return(numeric(n))
  joined_q <- if (length(q_toks) > 1L) paste(q_toks, collapse = "") else NULL

  nm_l <- tolower(ifelse(is.na(names_vec), "", names_vec))
  lb_l <- tolower(ifelse(is.na(labels_vec), "", labels_vec))
  tp_l <- tolower(ifelse(is.na(topics_vec), "", topics_vec))

  prim_list <- lapply(seq_len(n), function(i) unique(c(.tus_fuzzy_tokenize(nm_l[i]), .tus_fuzzy_tokenize(lb_l[i]))))
  tp_list <- lapply(seq_len(n), function(i) setdiff(.tus_fuzzy_tokenize(tp_l[i]), prim_list[[i]]))
  vocab <- unique(c(unlist(prim_list, use.names = FALSE), unlist(tp_list, use.names = FALSE)))

  all_q <- c(q_toks, joined_q)
  sim_map <- stats::setNames(lapply(all_q, function(qt) {
    if (!length(vocab)) return(numeric(0))
    stats::setNames(vapply(vocab, .tus_fuzzy_token_sim, numeric(1), a = qt), vocab)
  }), all_q)

  out <- numeric(n)
  for (i in seq_len(n)) {
    if (grepl(q, nm_l[i], fixed = TRUE) || grepl(q, lb_l[i], fixed = TRUE)) {
      out[i] <- 1.0
      next
    }
    if (grepl(q, tp_l[i], fixed = TRUE)) {
      out[i] <- 0.96
      next
    }
    pt <- prim_list[[i]]
    tt <- tp_list[[i]]
    best_for <- function(qt) {
      sm <- sim_map[[qt]]
      b1 <- if (length(pt)) max(sm[pt]) else 0.0
      b2 <- if (length(tt)) 0.94 * max(sm[tt]) else 0.0
      max(b1, b2)
    }
    scores <- vapply(q_toks, best_for, numeric(1))
    out[i] <- if (length(q_toks) == 1L) {
      scores[1]
    } else {
      combo <- if (min(scores) < 0.70) min(scores) else mean(scores)
      max(combo, best_for(joined_q))
    }
  }
  out
}
