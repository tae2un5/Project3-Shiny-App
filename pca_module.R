# =============================================================================
# PCA tab (Shiny module) - shoe photos, PCA score maps, PC selection, validation
#   source("pca_module.R")
#   UI    : pca_ui("pca")
#   Server: pca_server("pca")
# Needs (relative to the app folder): pca/pca_model.rds, pca/pca_study.rds,
#   pca/shoes/NNNN.png (2,000 photos), pca/shoes_meta.csv
# Packages: shiny, magick, plotly
# All helpers live in a private environment so they cannot clash with other tabs.
# =============================================================================
library(shiny)
library(magick)

PCA_DIR <- "pca"
.pca_env <- new.env(parent = globalenv())
local({

read_shoe <- function(path) {
  img <- image_read(path)
  as.numeric(t(matrix(as.integer(image_data(img, channels = "gray")), 64, 64)))
}

build_model <- function(shoe_dir = file.path(PCA_DIR, "shoes"), meta_file = file.path(PCA_DIR, "shoes_meta.csv"), n_pc = 100) {
  meta  <- read.csv(meta_file)
  meta  <- meta[order(meta$id), ]
  files <- file.path(shoe_dir, sprintf("%04d.png", meta$id))
  X <- t(vapply(files, read_shoe, numeric(4096)))
  pca <- prcomp(X, center = TRUE, scale. = FALSE, rank. = n_pc)
  list(x_bar         = pca$center,
       V             = pca$rotation,
       Z             = pca$x,
       var_explained = pca$sdev^2 / sum(pca$sdev^2),
       id            = meta$id,
       category      = meta$category)
}

if (file.exists(file.path(PCA_DIR, "pca_model.rds"))) {
  model <- readRDS(file.path(PCA_DIR, "pca_model.rds"))
} else {
  model <- build_model()
  saveRDS(model, file.path(PCA_DIR, "pca_model.rds"))
}

project <- function(x, model, K) {
  V_K <- model$V[, 1:K, drop = FALSE]
  drop(crossprod(V_K, x - model$x_bar))
}

rebuild <- function(z, model) {
  K <- length(z)
  model$x_bar + drop(model$V[, 1:K, drop = FALSE] %*% z)
}

plot_shoe <- function(v, main = "", type = c("photo", "diff")) {
  type <- match.arg(type)
  m <- matrix(v, 64, 64, byrow = TRUE)
  m <- t(m[64:1, ])
  if (type == "photo") {
    image(pmin(pmax(m, 0), 255), zlim = c(0, 255), col = gray.colors(256, 0, 1),
          axes = FALSE, asp = 1, main = main)
  } else {
    lim <- max(abs(m))
    image(m, zlim = c(-lim, lim),
          col = hcl.colors(101, "Blue-Red 3"), axes = FALSE, asp = 1, main = main)
  }
}

STUDY_SEED <- 2026
N_POOL     <- 50
N_GRID     <- 20

nearest5 <- function(Ztr, Zq, k = 5) {
  D2 <- outer(rowSums(Zq^2), rowSums(Ztr^2), "+") - 2 * tcrossprod(Zq, Ztr)
  nn <- matrix(0L, nrow(Zq), k)
  for (j in seq_len(k)) {
    m <- max.col(-D2, ties.method = "first")
    nn[, j] <- m
    D2[cbind(seq_len(nrow(D2)), m)] <- Inf
  }
  nn
}

vote_rows <- function(lab) {
  cats <- sort(unique(as.vector(lab)))
  L    <- matrix(match(lab, cats), nrow(lab))
  cnt  <- matrix(vapply(seq_along(cats), function(c) rowSums(L == c), numeric(nrow(L))),
                 nrow(L))
  mx   <- apply(cnt, 1, max)
  win  <- matrix(cnt[cbind(rep(seq_len(nrow(L)), ncol(L)), as.vector(L))] == rep(mx, ncol(L)),
                 nrow(L))
  lab[cbind(seq_len(nrow(L)), max.col(win * 1, ties.method = "first"))]
}

predict_category <- function(Ztr, ytr, Zq) {
  vote_rows(matrix(ytr[nearest5(Ztr, Zq)], nrow(Zq)))
}

f_stat <- function(Z, yy) {
  apply(Z, 2, function(z) {
    m <- tapply(z, yy, mean); n <- tapply(z, yy, length)
    b <- sum(n * (m - mean(z))^2) / (length(m) - 1)
    w <- sum((z - m[yy])^2) / (length(z) - length(m))
    b / w
  })
}

one_se_pick <- function(curve) {
  best <- which.max(curve$mean)
  min(curve$K[curve$mean >= curve$mean[best] - curve$se[best]])
}

mcnemar_p <- function(right_a, right_b) {
  b <- sum(right_a & !right_b); c <- sum(!right_a & right_b)
  if (b + c == 0) return(1)
  stats::mcnemar.test(matrix(c(0, b, c, 0), 2))$p.value
}

ENGINES <- c("1. Original (PC1-20)",
             "2. Variance order, best K",
             "3. Variance order, whitened",
             "4. F order, whitened",
             "5. Forward selection, whitened")

build_pca_study <- function(model, shoe_dir = file.path(PCA_DIR, "shoes")) {
  set.seed(STUDY_SEED)
  y    <- model$category
  cats <- sort(unique(y))
  X    <- t(vapply(file.path(shoe_dir, sprintf("%04d.png", model$id)),
                   read_shoe, numeric(4096)))

  test_idx  <- sort(unlist(lapply(cats, function(c) sample(which(y == c), 100))))
  train_idx <- setdiff(seq_along(y), test_idx)
  ytr <- y[train_idx]; yte <- y[test_idx]

  pca <- prcomp(X[train_idx, ], center = TRUE, scale. = FALSE, rank. = N_POOL)
  Ztr <- pca$x
  Zte <- sweep(X[test_idx, ], 2, pca$center) %*% pca$rotation
  sdv <- pca$sdev[seq_len(N_POOL)]
  var_explained <- pca$sdev^2 / sum(pca$sdev^2)
  white <- function(Z, cols) sweep(Z[, cols, drop = FALSE], 2, sdv[cols], "/")

  fold <- integer(length(ytr))
  for (c in cats) {
    ix <- which(ytr == c)
    fold[ix] <- sample(rep(1:5, length.out = length(ix)))
  }
  train_acc <- function(Zs) {
    vapply(1:5, function(f) {
      tr <- fold != f
      mean(predict_category(Zs[tr, , drop = FALSE], ytr[tr], Zs[!tr, , drop = FALSE]) == ytr[!tr])
    }, numeric(1))
  }
  summarise <- function(a) c(mean = mean(a), se = sd(a) / sqrt(length(a)))

  F_train <- f_stat(Ztr, ytr)

  pair_acc <- matrix(NA_real_, N_GRID, N_GRID)
  for (i in 1:N_GRID) for (j in i:N_GRID) {
    pair_acc[i, j] <- pair_acc[j, i] <- mean(train_acc(white(Ztr, unique(c(i, j)))))
  }
  tri <- t(combn(N_GRID, 3))
  tri_acc <- apply(tri, 1, function(cols) mean(train_acc(white(Ztr, cols))))
  ut <- which(upper.tri(pair_acc), arr.ind = TRUE)
  best_pair   <- sort(unname(ut[which.max(pair_acc[upper.tri(pair_acc)]), ]))
  tri_rank    <- order(-tri_acc)
  best_triple <- tri[tri_rank[1], ]
  second_triple <- tri[tri_rank[2], ]

  map_sets <- list(1:2, 1:3, best_pair, best_triple, second_triple)
  names(map_sets) <- c("PC1-PC2", "PC1-PC2-PC3",
                       paste0("PC", paste(best_pair, collapse = "-PC")),
                       paste0("PC", paste(best_triple, collapse = "-PC")),
                       paste0("PC", paste(second_triple, collapse = "-PC")))
  map_stats <- do.call(rbind, lapply(names(map_sets), function(nm) {
    cols <- map_sets[[nm]]
    s <- summarise(train_acc(white(Ztr, cols)))
    data.frame(map = nm, dims = length(cols), variance = sum(var_explained[cols]),
               acc = s[["mean"]], se = s[["se"]])
  }))

  curve_of <- function(fun, grid = 1:N_POOL) {
    do.call(rbind, lapply(grid, function(K) {
      s <- summarise(fun(K)); data.frame(K = K, mean = s[["mean"]], se = s[["se"]])
    }))
  }
  cv2 <- curve_of(function(K) train_acc(Ztr[, 1:K, drop = FALSE]))
  cv3 <- curve_of(function(K) train_acc(white(Ztr, 1:K)))
  F_fold <- lapply(1:5, function(f) order(-f_stat(Ztr[fold != f, ], ytr[fold != f])))
  cv4 <- curve_of(function(K) {
    vapply(1:5, function(f) {
      cols <- F_fold[[f]][1:K]; tr <- fold != f; Zs <- white(Ztr, cols)
      mean(predict_category(Zs[tr, , drop = FALSE], ytr[tr], Zs[!tr, , drop = FALSE]) == ytr[!tr])
    }, numeric(1))
  })
  fwd_path <- integer(0); fwd_rows <- list()
  for (step in 1:30) {
    cand <- setdiff(1:N_POOL, fwd_path)
    res  <- lapply(cand, function(p) train_acc(white(Ztr, c(fwd_path, p))))
    pick <- which.max(vapply(res, mean, numeric(1)))
    fwd_path <- c(fwd_path, cand[pick])
    s <- summarise(res[[pick]])
    fwd_rows[[step]] <- data.frame(K = step, mean = s[["mean"]], se = s[["se"]])
  }
  cv5 <- do.call(rbind, fwd_rows)

  F_order <- order(-F_train)
  k2 <- one_se_pick(cv2); k3 <- one_se_pick(cv3); k4 <- one_se_pick(cv4); k5 <- one_se_pick(cv5)
  cols <- list(1:20, 1:k2, 1:k3, F_order[1:k4], fwd_path[1:k5])
  tr_feats <- list(Ztr[, 1:20], Ztr[, 1:k2], white(Ztr, 1:k3), white(Ztr, F_order[1:k4]), white(Ztr, fwd_path[1:k5]))
  te_feats <- list(Zte[, 1:20], Zte[, 1:k2], white(Zte, 1:k3), white(Zte, F_order[1:k4]), white(Zte, fwd_path[1:k5]))
  train_mean <- c(cv2$mean[20], cv2$mean[k2], cv3$mean[k3], cv4$mean[k4], cv5$mean[k5])

  preds <- sapply(1:5, function(i) predict_category(tr_feats[[i]], ytr, te_feats[[i]]))
  colnames(preds) <- ENGINES
  right <- preds == yte
  acc <- colMeans(right); se <- sqrt(acc * (1 - acc) / length(yte))
  results <- data.frame(
    engine = ENGINES, n_pc = lengths(cols),
    pcs = vapply(cols, function(v) if (length(v) <= 10) paste(v, collapse = ", ")
                 else paste0(paste(head(v, 8), collapse = ", "), ", ..."), ""),
    train_acc = train_mean, test_acc = acc, lo = acc - 1.96 * se, hi = acc + 1.96 * se,
    p_vs_original = c(NA, vapply(2:5, function(i) mcnemar_p(right[, 1], right[, i]), numeric(1))))

  list(cats = cats, train_id = model$id[train_idx], test_id = model$id[test_idx],
       ytr = ytr, yte = yte, center = pca$center, V = pca$rotation, sdev = sdv,
       Ztr = Ztr, Zte = Zte, var_explained = var_explained, F_train = F_train,
       best_pair = best_pair, best_triple = best_triple, second_triple = second_triple,
       map_stats = map_stats,
       fwd_path = fwd_path, fwd_curve = cv5, results = results, preds = preds)
}

if (file.exists(file.path(PCA_DIR, "pca_study.rds"))) {
  study <- readRDS(file.path(PCA_DIR, "pca_study.rds"))
} else {
  study <- build_pca_study(model)
  saveRDS(study, file.path(PCA_DIR, "pca_study.rds"))
}

CAT_COL <- c(Boots = "#70483C", Sandals = "#F9C63D", Shoes = "#48945C", Slippers = "#CC2027")
CAT_PCH <- c(Boots = 16, Sandals = 17, Shoes = 15, Slippers = 18)
ENG_COL <- setNames(c("#7a7a7a", "#CC2027", "#F9C63D", "#48945C", "#70483C"), ENGINES)
HILITE  <- "#CC2027"; MUTED <- "#cfd3d8"
SEQ_RAMP <- colorRampPalette(c("#FFF5F5", "#F3B6B8", "#CC2027", "#6B0F13"))(100)
INK <- "#191919"; INK2 <- "#666666"; GRID <- "#e6e6e6"

pct <- function(x, d = 1) paste0(formatC(100 * x, format = "f", digits = d), "%")

base_plot_setup <- function(mar = c(4.2, 4.5, 2.2, 1)) {
  par(mar = mar, las = 1, col.axis = INK2, col.lab = INK, col.main = INK,
      fg = INK2, cex.axis = 0.85, cex.lab = 0.95, cex.main = 1, font.main = 2, bty = "l")
}

score_plot <- function(x, y, cats, xlab, ylab, main = "", mark = NULL) {
  base_plot_setup()
  plot(x, y, type = "n", xlab = xlab, ylab = ylab, main = main)
  abline(h = 0, v = 0, col = GRID)
  set.seed(1); ord <- sample(seq_along(x))
  points(x[ord], y[ord], pch = CAT_PCH[cats[ord]], cex = 0.55,
         col = adjustcolor(CAT_COL[cats[ord]], 0.6))
  if (!is.null(mark)) {
    points(mark[1], mark[2], pch = 8, cex = 2.2, lwd = 3, col = INK)
    text(mark[1], mark[2], "Selected photo", pos = 3, font = 2, cex = 0.85, col = INK)
  }
  legend("topright", names(CAT_COL), col = CAT_COL, pch = CAT_PCH, bty = "n",
         cex = 0.8, text.col = INK, pt.cex = 1.1)
}

score_3d <- function(Z3, cats, labs, mark = NULL) {
  p <- plotly::plot_ly()
  for (c in names(CAT_COL)) {
    k <- cats == c
    p <- plotly::add_trace(p, x = Z3[k, 1], y = Z3[k, 2], z = Z3[k, 3],
                           type = "scatter3d", mode = "markers", name = c,
                           marker = list(size = 1.6, color = CAT_COL[[c]], opacity = 0.9),
                           hovertemplate = paste0(c, "<extra></extra>"))
  }
  if (!is.null(mark)) {
    p <- plotly::add_trace(p, x = mark[1], y = mark[2], z = mark[3], type = "scatter3d",
                           mode = "markers", name = "Selected photo",
                           marker = list(size = 6, color = INK, symbol = "diamond-open"))
  }
  plotly::layout(p, legend = list(itemsizing = "constant"),
                 margin = list(l = 0, r = 0, t = 0, b = 0),
                 scene = list(aspectmode = "cube",
                              camera = list(eye = list(x = 1.6, y = 1.6, z = 0.9)),
                              xaxis = list(title = labs[1]), yaxis = list(title = labs[2]),
                              zaxis = list(title = labs[3])))
}

heat_table <- function(M, main = "", xlab = "", ylab = "", zlim = range(M)) {
  base_plot_setup(mar = c(4.5, 7, 2.5, 1))
  nr <- nrow(M); nc <- ncol(M)
  image(1:nc, 1:nr, t(M[nr:1, , drop = FALSE]), col = SEQ_RAMP, zlim = zlim,
        axes = FALSE, xlab = xlab, ylab = "", main = main)
  axis(1, 1:nc, colnames(M), tick = FALSE, cex.axis = 0.8)
  axis(2, 1:nr, rev(rownames(M)), tick = FALSE, cex.axis = 0.8)
  mtext(ylab, 2, line = 5.5, las = 0, col = INK, cex = 0.9)
  for (i in 1:nr) for (j in 1:nc) {
    v <- M[i, j]
    text(j, nr - i + 1, v, cex = 0.9, font = 2, col = if (v > mean(zlim)) "white" else INK)
  }
}

caption <- function(title, means = NULL, so = NULL) {
  div(class = "pca-cap",
      div(class = "pca-cap-title", title),
      if (!is.null(means)) p(tags$b("Means: "), means),
      if (!is.null(so)) p(tags$b("⇒ "), so))
}

S_MAP  <- study$map_stats
S_RES  <- study$results
S_ORIG <- S_RES[1, ]
S_BEST <- S_RES[which.max(S_RES$test_acc), ]
S_TRI  <- S_MAP$map[4]
S_PAIR <- S_MAP$map[3]
S_TRI2 <- S_MAP$map[5]
BEST_MAP <- which.max(S_MAP$acc)

pca_css <- tags$style(HTML("
  .pca-cap { background:#f7f7f5; border-left:3px solid #F9C63D; padding:10px 14px;
             font-size:13.5px; line-height:1.5; color:#333; margin:4px 0 16px 0; }
  .pca-cap p { margin:0 0 6px 0; }
  .pca-cap ul { padding-left:18px; margin:0 0 6px 0; }
  .pca-cap-title { font-weight:700; font-size:16px; color:#191919; margin-bottom:8px; }
  .pca-lead { color:#555; margin:10px 0 12px 0; }
  .pca-page { padding-top:14px; }
  .pca-page h4 { margin-top:26px; padding-top:14px; border-top:1px solid #eee; }
  .pca-page h4.first { border-top:none; padding-top:0; margin-top:10px; }
"))


pca_css2 <- "
.pca-root .nav-tabs{border-bottom:2px solid #E5E7EB;margin-bottom:18px}
.pca-root .nav-tabs>li>a{color:#6B7280;font-weight:600;border:none;padding:8px 14px}
.pca-root .nav-tabs>li.active>a,.pca-root .nav-tabs>li.active>a:hover{color:#70483C;background:#fff;border:none;border-bottom:3px solid #F9C63D}
.pca-root h4{font-weight:700;color:#70483C}
.pca-root .form-control,.pca-root .selectize-input{border-radius:8px;border-color:#E5E7EB}
.pca-root .irs--shiny .irs-bar,.pca-root .irs--shiny .irs-handle{background:#F9C63D;border-color:#D9A400}
"
pca_ui <- function(id) {
  ns <- NS(id)
tab_overview <- tabPanel("1. Overview", div(class = "pca-page",
  fluidRow(
    column(3, numericInput(ns("pca_id"), "Catalogue photo id (1-2000)", 1, 1, 2000)),
    column(4, sliderInput(ns("pca_K"), "Number of PCs (K)", 1, 100, 20)),
    column(5, p(class = "pca-lead", "Pick any catalogue photo. Every plot on this page follows it."))
  ),
  fluidRow(
    column(4, plotOutput(ns("sel_photo"), height = "240px")),
    column(4, plotOutput(ns("average_shoe"), height = "240px"),
      caption("Average shoe (x̄)",
        means = "the pixel-by-pixel mean of all 2,000 catalogue photos. Dark pixels are covered by most shoes; the blurry rim is where shoes disagree in shape.",
        so = "PCA describes every shoe by how it differs from this average, so the average is subtracted first. New photos subtract the same catalogue average.")),
    column(4, plotOutput(ns("photo_difference"), height = "240px"),
      caption("Difference image (x − x̄)",
        means = "the selected photo minus the average shoe. Red = the photo is brighter than average there, blue = darker, white = no difference.",
        so = "this difference, 4,096 numbers long, is what PCA compresses into a few scores."))
  ),
  fluidRow(
    column(8, plotOutput(ns("eigenshoes"), height = "360px")),
    column(4, caption("Eigenshoes: the first eight PCs",
      means = tagList("each PC drawn as a 64 × 64 image with the share of variance it explains. A photo scores high on a PC when it is brighter than average where the eigenshoe is red and darker where it is blue. The sign of a PC is arbitrary, so high and low only mean opposite ends."),
      so = "PC1 mostly follows how dark and large the shoe body is; PC2 contrasts the tall ankle area with the flat toe area, i.e. shoe height. These are our interpretations, not something PCA guarantees."))
  ),
  fluidRow(
    column(8, plotOutput(ns("pc_scores_plot"), height = "280px")),
    column(4, caption("PC scores of the selected photo",
      means = "score k = eigenshoe k · (x − x̄). A long bar means that eigenshoe is a large part of the photo; the sign says which end of the PC it sits on.",
      so = "the search compares these K numbers instead of 4,096 pixels: the catalogue shoes with the closest scores are the matches."))
  ),
  fluidRow(
    column(8, plotOutput(ns("rebuild_plot"), height = "250px")),
    column(4, caption("Rebuilding the photo from its scores",
      means = "average shoe + Σ score × eigenshoe, using the first 1, 3, 5 and 20 PCs. The outline appears within a few PCs; laces, textures and logos need many more.",
      so = "a small K keeps the overall shape, which is what matching needs. Fine detail is mostly ignored by the search."))
  ),
  fluidRow(
    column(6, plotOutput(ns("scree_plot"), height = "300px"),
      caption("Variance of each PC",
        means = sprintf("PC1 alone explains %s of the pixel variance and PC2 %s; from PC12 on, each PC adds less than 1%%.",
                        pct(model$var_explained[1]), pct(model$var_explained[2])),
        so = "PCA ranks PCs by how much the photos vary along them. That is not the same as how well a PC separates boots, sandals, shoes and slippers. Part 2 measures that second kind of importance.")),
    column(6, plotOutput(ns("variance_plot"), height = "300px"),
      caption("Cumulative variance",
        means = textOutput(ns("variance_text"), inline = TRUE),
        so = sprintf("K = 20 keeps %s of the variance with 0.5%% of the original 4,096 numbers. Keeping more variance does not always mean better matching (see Part 2).",
                     pct(sum(model$var_explained[1:20])))))
  ),
  h4("What does one PC capture?"),
  fluidRow(
    column(8, plotOutput(ns("pc_extremes"), height = "330px")),
    column(4,
      selectInput(ns("pc_meaning"), "Principal component", setNames(1:20, paste0("PC", 1:20)), selected = 2),
      caption("Shoes at the two ends of one PC",
        means = "the eigenshoe, the five catalogue shoes with the lowest score (top row) and the five with the highest (bottom row). Whatever changes between the rows is what this PC measures.",
        so = "this is how we name a PC (for example PC2 = height). Names are read off the pictures; PCA itself only gives a direction."))
  ),
  fluidRow(
    column(7, plotOutput(ns("pc_box_full"), height = "300px")),
    column(5, caption("Scores of this PC by category",
      means = "boxes at different heights mean this PC tells those categories apart; boxes at the same height mean it does not.",
      so = "some low-variance PCs separate categories better than high-variance ones. Part 2 turns this into a number."))
  )
))

tab_selection <- tabPanel("2. PC importance & selection", div(class = "pca-page",
  p(class = "pca-lead",
    "From here on, PCA is refitted on 1,600 training photos only. The other 400 photos are locked away for Part 3.",
    "Matching accuracy below = how often a photo's five closest training shoes vote for its true category."),
  h4(class = "first", "2D vs 3D score map"),
  fluidRow(
    column(6,
      radioButtons(ns("map2d_choice"), NULL, inline = TRUE,
                   choices = setNames(c("top2", "best2"), c("PC1-PC2", paste0("Best pair (", S_PAIR, ")")))),
      plotOutput(ns("map2d_train"), height = "390px"),
      caption("2D score map",
        means = "the 1,600 training photos on two PCs. On PC1 × PC2 boots separate along PC2, but sandals, shoes and slippers pile on top of each other.",
        so = sprintf("PC1 and PC2 hold %s of the variance, yet they give only %s matching accuracy. The best pair (%s) holds far less variance and still does better (%s).",
                     pct(S_MAP$variance[1]), pct(S_MAP$acc[1]), S_PAIR, pct(S_MAP$acc[3])))),
    column(6,
      radioButtons(ns("map3d_choice"), NULL, inline = TRUE,
                   choices = setNames(c("top3", "second3", "best3"),
                                      c("PC1-PC2-PC3", paste0("2nd best (", S_TRI2, ")"),
                                        paste0("Best (", S_TRI, ")")))),
      plotly::plotlyOutput(ns("map3d_train"), height = "390px"),
      caption("3D score map (drag to rotate)",
        means = "the same photos with a third PC as depth; the black diamond is the selected photo from Part 1. PC3 lifts shoes (white soles, laces) away from boots, a split that PC1 and PC2 alone cannot show.",
        so = sprintf("adding PC3 raises matching accuracy from %s to %s. The best triple (%s) reaches %s; the best triple that keeps PC1 (%s) is close behind at %s.",
                     pct(S_MAP$acc[1]), pct(S_MAP$acc[2]), S_TRI, pct(S_MAP$acc[4]), S_TRI2, pct(S_MAP$acc[5]))))
  ),
  fluidRow(
    column(7, plotOutput(ns("map_stats_plot"), height = "300px")),
    column(5, caption("Which map separates the categories best?",
      means = "matching accuracy using only the map's axes (± 1 standard error; dashed line = 25% chance). The best pair and the two best triples were searched over all pairs and triples of PC1-PC20.",
      so = sprintf("3D beats 2D. Both top triples keep PC2 (height) and add one axis that splits shoes from slippers (PC6 or PC4). %s wins without PC1; %s keeps PC1 and is only %.1f points behind, so PC1 is not useless, just mostly repeating PC2's boots split.",
                   S_TRI, S_TRI2, 100 * (S_MAP$acc[4] - S_MAP$acc[5]))))
  ),
  h4("Variance vs separating power"),
  fluidRow(
    column(8, plotOutput(ns("var_vs_f"), height = "420px")),
    column(4, caption("Two ways to rank a PC",
      means = "top: share of variance per PC (what PCA maximises). Bottom: F = (variance between category means) ÷ (variance within categories). A large F means the four categories sit at clearly different places on that PC.",
      so = sprintf("the rankings disagree. PC2 has the highest F (%.0f), well above PC1 (%.0f). PC6 (F = 62) outranks PC4 and PC5, and PC15 (F = 32) outranks PC5 and PC7-PC14.",
                   study$F_train[2], study$F_train[1])))
  ),
  fluidRow(
    column(6, plotOutput(ns("rank_rank"), height = "360px")),
    column(6, caption("Variance rank vs F rank",
      means = "each of the first 50 PCs placed by its variance rank and its F rank. Red points above the dashed diagonal separate categories better than their variance suggests; yellow points below it carry more variance than category information.",
      so = "this is the dilemma in one picture: choosing PCs by variance keeps the most information about the photos, but not necessarily the most information about the category."))
  ),
  h4("One PC up close"),
  fluidRow(
    column(3,
      selectInput(ns("pc_box"), "Principal component (training PCA)", setNames(1:50, paste0("PC", 1:50)), selected = 6),
      plotOutput(ns("pc_box_eigen"), height = "200px")),
    column(5, plotOutput(ns("pc_box_train"), height = "300px")),
    column(4, caption("One PC, all four categories",
      means = "the chosen PC's eigenshoe and its training scores by category. Compare PC6 (small variance, large F) with PC5 (larger variance, small F).",
      so = "PC6 contrasts sleek lace-up shoes with bulky, fluffy slippers, so it splits shoes from slippers even though it explains little variance."))
  ),
  h4("Which PCs should the search use?"),
  fluidRow(
    column(7, plotOutput(ns("engine_bars"), height = "300px")),
    column(5, caption("Five ways to choose the PCs",
      means = tags$ul(
        tags$li(tags$b("1"), ": the Project 2 app, the first 20 PCs as they are."),
        tags$li(tags$b("2"), ": the first K PCs, with K picked by accuracy."),
        tags$li(tags$b("3"), ": the first K PCs, whitened (each score ÷ its standard deviation), so later PCs count as much as PC1."),
        tags$li(tags$b("4"), ": the K PCs with the largest F, whitened."),
        tags$li(tags$b("5"), ": forward selection: start empty and keep adding the PC that raises accuracy most, whitened.")),
      so = sprintf("choosing K alone changes little (2 vs 1). Whitening helps (3), and choosing PCs by how well they separate categories helps most (5: %s vs %s). All of this used only the training photos; Part 3 checks it on unseen photos.",
                   pct(S_RES$train_acc[5]), pct(S_RES$train_acc[1]))))
  ),
  fluidRow(
    column(7, plotOutput(ns("forward_path"), height = "300px")),
    column(5, caption("Which PCs did forward selection pick?",
      means = sprintf("the order in which PCs were added and the accuracy after each step; darker bars are the %d PCs kept. It starts with PC%d, PC%d and PC%d, the same PCs that make the best map, and adds PC1 only at step %d.",
                      S_RES$n_pc[5], study$fwd_path[1], study$fwd_path[2], study$fwd_path[3], which(study$fwd_path == 1)),
      so = "the PC with the most variance is not the first one a category-focused search would choose."))
  )
))

tab_validation <- tabPanel("3. Validation", div(class = "pca-page",
  h4(class = "first", "Test design"),
  fluidRow(
    column(7, plotOutput(ns("split_plot"), height = "190px")),
    column(5, caption("How the 2,000 photos were used",
      means = "400 photos (100 per category, seed 2026) were set aside before anything else. PCA and every choice in Part 2 used only the other 1,600.",
      so = "each engine then searched the 1,600 training photos once for each test photo, so the test score is an honest estimate for new photos."))
  ),
  fluidRow(
    column(5, tableOutput(ns("split_table"))),
    column(7, caption("Why 400 test photos?",
      means = "accuracy measured on n photos has a standard error of about √(p(1−p)/n). Near 75% accuracy, n = 400 gives a 95% interval of about ±4 percentage points; n = 200 would give about ±6.",
      so = "20% for testing keeps the interval usable and leaves 400 photos per category for the catalogue the search runs on."))
  ),
  h4("Results on 400 unseen photos"),
  fluidRow(
    column(8, plotOutput(ns("test_dots"), height = "320px")),
    column(4, caption("Test accuracy of each engine",
      means = "filled dot = accuracy on the test photos, line = 95% interval, open diamond = training accuracy from Part 2. The dashed line is the original app.",
      so = sprintf("%s scores %s against %s for the original (+%.1f points, McNemar p = %.3f). Training and test rank the engines almost identically.",
                   S_BEST$engine, pct(S_BEST$test_acc), pct(S_ORIG$test_acc),
                   100 * (S_BEST$test_acc - S_ORIG$test_acc), S_BEST$p_vs_original)))
  ),
  fluidRow(
    column(8, tableOutput(ns("test_table"))),
    column(4, caption("A note on the p-values",
      means = "p compares each engine with the original on the photos where the two disagree (McNemar's test).",
      so = "four engines were compared with the original, so one may look better by luck. After a Bonferroni correction (p < 0.0125) engine 5's gain is suggestive rather than proven."))
  ),
  h4("Where the engines disagree"),
  fluidRow(
    column(4,
      selectInput(ns("cmp_engine"), "Compare the original with", S_RES$engine[-1], selected = S_BEST$engine),
      caption("Confusion matrices",
        means = "rows = true category, columns = predicted category for the 400 test photos; the diagonal holds the correct predictions.",
        so = "most mistakes are shoes ↔ slippers and sandals ↔ slippers: low shoes look alike in silhouette. Engine 5 removes most of the boots errors.")),
    column(8, plotOutput(ns("confusion_pair"), height = "330px"))
  ),
  fluidRow(
    column(5, plotOutput(ns("agree_plot"), height = "250px")),
    column(7, caption("Photo by photo",
      means = "how many test photos both engines got right, both got wrong, or only one got right. McNemar's test uses only the two middle bars.",
      so = textOutput(ns("agree_text"), inline = TRUE)))
  ),
  h4("Examples"),
  plotOutput(ns("flip_examples"), height = "370px"),
  caption("Photos fixed and broken by the new engine",
    means = "top row: test photos the original got wrong and the chosen engine got right; bottom row: the reverse. Each title shows the true category, then original → new prediction.",
    so = "for engine 5 the gain is largest on the darkest quarter of test photos (64% → 75% correct). With raw scores PC1, which mostly measures how dark the shoe is, dominates the distance, so dark shoes were matched by darkness more than by shape. Whitening and forward selection let shape PCs count.")
))


  tagList(pca_css, tags$style(HTML(pca_css2)),
          div(class = "pca-root",
              tabsetPanel(id = ns("main"), tab_overview, tab_selection, tab_validation)))
}

pca_preview <- function() list(
  orig = S_ORIG$test_acc, best = S_BEST$test_acc, best_name = S_BEST$engine,
  n_test = length(study$yte), n_photos = length(model$id))
pca_server <- function(id) moduleServer(id, function(input, output, session) {

  sel_id <- reactive({
    id <- input$pca_id
    validate(need(!is.na(id) && id == round(id) && id %in% model$id,
                  "Catalogue id must be a whole number from 1 to 2000."))
    id
  })
  selected_shoe <- reactive({
    read_shoe(file.path(PCA_DIR, "shoes", sprintf("%04d.png", sel_id())))
  })
  K_sel <- reactive({
    req(input$pca_K)
    min(input$pca_K, ncol(model$V))
  })

  output$sel_photo <- renderPlot({
    par(mar = c(0.5, 0.5, 2, 0.5))
    plot_shoe(selected_shoe(), main = paste0("Selected photo: id ", sel_id(), " (",
                                             model$category[model$id == sel_id()], ")"))
  })

  output$average_shoe <- renderPlot({
    par(mar = c(0.5, 0.5, 2, 0.5))
    plot_shoe(model$x_bar, main = "Average shoe")
  })

  output$photo_difference <- renderPlot({
    par(mar = c(0.5, 0.5, 2, 0.5))
    plot_shoe(selected_shoe() - model$x_bar, main = "Photo − average shoe", type = "diff")
  })

  output$eigenshoes <- renderPlot({
    par(mfrow = c(2, 4), mar = c(0.5, 0.5, 2.2, 0.5))
    for (i in 1:8) {
      plot_shoe(model$V[, i], type = "diff",
                main = paste0("PC", i, " (", pct(model$var_explained[i]), ")"))
    }
  })

  output$pc_scores_plot <- renderPlot({
    K <- K_sel()
    z <- project(selected_shoe(), model, K)
    base_plot_setup(mar = c(4.2, 4.5, 2, 1))
    lim <- max(abs(z))
    barplot(z, col = ifelse(z >= 0, "#CC2027", "#F9C63D"), border = NA,
            ylim = c(-lim, lim) * 1.1, ylab = "Score", space = 0.25,
            names.arg = if (K <= 30) paste0("PC", seq_len(K)) else seq_len(K),
            cex.names = 0.7, las = 2, main = paste("First", K, "PC scores of the selected photo"))
    abline(h = 0, col = INK2)
  })

  output$rebuild_plot <- renderPlot({
    x <- selected_shoe()
    par(mfrow = c(1, 4), mar = c(0.5, 0.5, 2.2, 0.5))
    for (K in c(1, 3, 5, 20)) plot_shoe(rebuild(project(x, model, K), model), main = paste("K =", K))
  })

  output$scree_plot <- renderPlot({
    ve <- 100 * model$var_explained[1:30]
    base_plot_setup()
    barplot(ve, names.arg = 1:30, col = "#CC2027", border = NA, space = 0.3,
            xlab = "Principal component", ylab = "Variance explained (%)",
            main = "Variance explained by each PC", cex.names = 0.7)
    abline(h = 1, lty = 2, col = INK2)
    text(37, 1, "1%", pos = 3, cex = 0.75, col = INK2, xpd = TRUE)
  })

  output$variance_text <- renderText({
    K <- K_sel()
    paste0("the total variance kept by the first K PCs; the dot is K = ", K, ", which keeps ",
           pct(sum(model$var_explained[seq_len(K)])), ". 50 PCs keep ",
           pct(sum(model$var_explained[1:50])), ".")
  })

  output$variance_plot <- renderPlot({
    cv <- cumsum(model$var_explained) * 100
    n_pc <- min(100, length(cv))
    base_plot_setup()
    plot(seq_len(n_pc), cv[seq_len(n_pc)], type = "n", ylim = c(0, 100),
         xlab = "Number of PCs (K)", ylab = "Cumulative variance (%)",
         main = "Cumulative variance explained")
    abline(h = c(50, 75), col = GRID)
    lines(seq_len(n_pc), cv[seq_len(n_pc)], lwd = 2, col = "#CC2027")
    k <- min(K_sel(), n_pc)
    points(k, cv[k], pch = 19, cex = 1.6, col = INK)
    text(k, cv[k], paste0("K = ", k, ": ", round(cv[k], 1), "%"), pos = 1, offset = 0.9,
         cex = 0.85, font = 2, col = INK)
  })

  output$pc_extremes <- renderPlot({
    p <- as.integer(input$pc_meaning)
    o <- order(model$Z[, p])
    low <- head(o, 5); high <- rev(tail(o, 5))
    graphics::layout(matrix(c(1, 2:6, 1, 7:11), 2, byrow = TRUE), widths = c(1.4, rep(1, 5)))
    par(mar = c(0.5, 0.5, 2.4, 0.5))
    plot_shoe(model$V[, p], type = "diff", main = paste0("PC", p, " eigenshoe"))
    for (i in c(low, high)) {
      plot_shoe(read_shoe(file.path(PCA_DIR, "shoes", sprintf("%04d.png", model$id[i]))),
                main = paste0(if (i %in% low) "low: " else "high: ", model$category[i], "\n",
                              round(model$Z[i, p])))
    }
  })

  cat_box <- function(z, cats, main, ylab) {
    base_plot_setup()
    f <- factor(cats, names(CAT_COL))
    boxplot(z ~ f, col = adjustcolor(CAT_COL, 0.35), border = CAT_COL, outline = FALSE,
            xlab = "", ylab = ylab, main = main, boxwex = 0.6, lwd = 1.5)
    abline(h = 0, col = GRID)
  }

  output$pc_box_full <- renderPlot({
    p <- as.integer(input$pc_meaning)
    Fp <- f_stat(model$Z[, p, drop = FALSE], model$category)
    cat_box(model$Z[, p], model$category,
            sprintf("PC%d scores by category  (variance %s, F = %.0f)", p, pct(model$var_explained[p]), Fp),
            paste0("PC", p, " score"))
  })

  study_mark <- reactive({
    drop(crossprod(study$V, selected_shoe() - study$center))
  })

  output$map2d_train <- renderPlot({
    cols <- if (identical(input$map2d_choice, "best2")) study$best_pair else 1:2
    acc <- S_MAP$acc[if (identical(input$map2d_choice, "best2")) 3 else 1]
    score_plot(study$Ztr[, cols[1]], study$Ztr[, cols[2]], study$ytr,
               paste0("PC", cols[1], " score"), paste0("PC", cols[2], " score"),
               sprintf("PC%d × PC%d  (matching accuracy %s)", cols[1], cols[2], pct(acc)),
               mark = study_mark()[cols])
  })

  output$map3d_train <- plotly::renderPlotly({
    cols <- switch(input$map3d_choice, best3 = study$best_triple,
                   second3 = study$second_triple, 1:3)
    score_3d(study$Ztr[, cols], study$ytr, paste0("PC", cols), mark = study_mark()[cols])
  })

  output$map_stats_plot <- renderPlot({
    ord <- c(1, 3, 2, 5, 4)
    ms <- S_MAP[ord, ]
    is_best <- ord == BEST_MAP
    col <- ifelse(is_best, HILITE, MUTED)
    lab <- c("PC1-PC2", paste0("Best pair\n", ms$map[2]), "PC1-PC2-PC3",
             paste0("2nd best triple\n", ms$map[4]), paste0("Best triple\n", ms$map[5]))
    base_plot_setup(mar = c(5, 4.5, 2.2, 1))
    bp <- barplot(100 * ms$acc, names.arg = lab, col = col, border = NA, ylim = c(0, 70),
                  ylab = "Matching accuracy (%)", main = "Accuracy using only the map's axes",
                  cex.names = 0.8)
    arrows(bp, 100 * (ms$acc - ms$se), bp, 100 * (ms$acc + ms$se),
           angle = 90, code = 3, length = 0.04, col = INK2)
    text(bp, 100 * ms$acc + 4, paste0(round(100 * ms$acc, 1), "%"), cex = 0.85,
         font = ifelse(is_best, 2, 1), col = INK)
    abline(v = mean(bp[2:3]), col = GRID, lwd = 2)
    mtext(c("2D", "3D"), 3, line = -1, at = c(mean(bp[1:2]), mean(bp[3:5])), cex = 0.8, col = INK2)
    abline(h = 25, lty = 2, col = INK2)
    text(par("usr")[2], 25, "chance", pos = 3, cex = 0.75, col = INK2, xpd = TRUE)
  })

  output$var_vs_f <- renderPlot({
    n <- 30
    ve <- 100 * study$var_explained[1:n]; Fv <- study$F_train[1:n]
    hi <- order(-Fv)[1:6]
    par(mfrow = c(2, 1))
    base_plot_setup(mar = c(1.5, 4.5, 2.2, 1))
    barplot(ve, col = "#F3B6B8", border = NA, space = 0.3, ylab = "Variance (%)",
            main = "Ranked by variance (what PCA maximises)")
    base_plot_setup(mar = c(4, 4.5, 2.2, 1))
    bp <- barplot(Fv, col = ifelse(seq_len(n) %in% hi, "#CC2027", "#F3B6B8"), border = NA,
                  space = 0.3, names.arg = 1:n, cex.names = 0.7, ylab = "F statistic",
                  xlab = "Principal component (training PCA)",
                  main = "Ranked by separating power (F between categories)")
    text(bp[hi], Fv[hi], paste0("PC", hi), pos = 3, cex = 0.75, font = 2, col = INK, xpd = TRUE)
    legend("topright", "six largest F", fill = "#CC2027", border = NA, bty = "n", cex = 0.8)
  })

  output$rank_rank <- renderPlot({
    n <- 50
    fr <- rank(-study$F_train[1:n])
    gap <- (1:n) - fr
    base_plot_setup()
    plot(1:n, fr, type = "n", xlab = "Variance rank (1 = most variance)",
         ylab = "F rank (1 = best separation)", main = "Variance rank vs F rank",
         xlim = c(1, n), ylim = c(n, 1))
    abline(0, 1, lty = 2, col = INK2)
    col <- ifelse(gap >= 5, "#CC2027", ifelse(gap <= -5, "#F9C63D", "#bdbdbd"))
    points(1:n, fr, pch = 19, cex = 1.1, col = col)
    lab <- sort(unique(c(2, 6, 15, which(abs(gap) >= 15))))
    text(lab, fr[lab], paste0("PC", lab), pos = 4, cex = 0.72, col = INK)
    legend("topright", c("separates better than its variance rank",
                         "separates worse than its variance rank", "about the same"),
           col = c("#CC2027", "#F9C63D", "#bdbdbd"), pch = 19, bty = "n", cex = 0.78)
  })

  output$pc_box_eigen <- renderPlot({
    p <- as.integer(input$pc_box)
    par(mar = c(0.5, 0.5, 2, 0.5))
    plot_shoe(study$V[, p], type = "diff", main = paste0("PC", p, " eigenshoe"))
  })

  output$pc_box_train <- renderPlot({
    p <- as.integer(input$pc_box)
    cat_box(study$Ztr[, p], study$ytr,
            sprintf("PC%d  (variance %s, F = %.1f, F rank %d of 50)", p,
                    pct(study$var_explained[p]), study$F_train[p], rank(-study$F_train)[p]),
            paste0("PC", p, " score"))
  })

  output$engine_bars <- renderPlot({
    r <- S_RES; n <- nrow(r)
    col <- ifelse(seq_len(n) == which.max(r$train_acc), HILITE, MUTED)
    base_plot_setup(mar = c(4.2, 14, 2.2, 3))
    bp <- barplot(rev(100 * r$train_acc), horiz = TRUE, names.arg = rev(r$engine), col = rev(col),
                  border = NA, xlim = c(0, 90), las = 1, cex.names = 0.8,
                  xlab = "Matching accuracy on training photos (%)", main = "Five engines, training photos only")
    text(rev(100 * r$train_acc), bp, sprintf("%.1f%%  (%d PCs)", rev(100 * r$train_acc), rev(r$n_pc)),
         pos = 4, cex = 0.8, col = INK, xpd = TRUE)
  })

  output$forward_path <- renderPlot({
    d <- study$fwd_curve
    k5 <- S_RES$n_pc[5]
    base_plot_setup(mar = c(4.5, 4.5, 2.2, 1))
    bp <- barplot(100 * d$mean, names.arg = paste0("PC", study$fwd_path), las = 2, border = NA,
                  col = ifelse(d$K <= k5, "#70483C", "#CDB8B0"), cex.names = 0.68,
                  ylim = c(0, 100), ylab = "Accuracy after adding (%)",
                  main = "Forward selection: PCs in the order they were added")
    abline(h = 100 * S_ORIG$train_acc, lty = 3, col = INK2)
    text(bp[c(1, 3, k5)], 100 * d$mean[c(1, 3, k5)], round(100 * d$mean[c(1, 3, k5)], 1),
         pos = 3, cex = 0.75, col = INK)
    legend("top", c(paste0("kept (first ", k5, ")"), "tried, not kept", "original app"),
           fill = c("#70483C", "#CDB8B0", NA), border = NA, lty = c(NA, NA, 3),
           col = c(NA, NA, INK2), bty = "n", cex = 0.78, horiz = TRUE)
  })

  output$split_plot <- renderPlot({
    base_plot_setup(mar = c(1, 1, 2.2, 1))
    plot(NA, xlim = c(0, 2000), ylim = c(1.2, 3), axes = FALSE, xlab = "", ylab = "",
         main = "2,000 catalogue photos")
    rect(0, 2.3, 2000, 2.85, col = "#e6e6e6", border = "white", lwd = 2)
    text(1000, 2.575, "2,000 photos, 500 per category", cex = 0.9, col = INK)
    rect(0, 1.3, 1600, 1.85, col = "#F3B6B8", border = "white", lwd = 2)
    text(800, 1.575, "training: 1,600", cex = 0.9, font = 2, col = INK)
    rect(1600, 1.3, 2000, 1.85, col = "#F9C63D", border = "white", lwd = 2)
    text(1800, 1.575, "test: 400", cex = 0.9, font = 2, col = "white")
    arrows(1000, 2.25, 800, 1.9, length = 0.08, col = INK2)
    arrows(1000, 2.25, 1800, 1.9, length = 0.08, col = INK2)
  })

  output$split_table <- renderTable({
    tab <- rbind(Training = table(factor(study$ytr, names(CAT_COL))),
                 Test = table(factor(study$yte, names(CAT_COL))))
    data.frame(Set = rownames(tab), tab, Total = rowSums(tab), check.names = FALSE)
  }, digits = 0, striped = TRUE, bordered = TRUE)

  output$test_dots <- renderPlot({
    r <- S_RES; n <- nrow(r); yy <- n:1
    base_plot_setup(mar = c(4.2, 14, 2.2, 1))
    plot(NA, xlim = c(65, 85), ylim = c(0.5, n + 0.5), yaxt = "n",
         xlab = "Accuracy (%)", ylab = "", main = "Accuracy on 400 unseen test photos")
    abline(v = seq(65, 85, 5), col = GRID)
    abline(v = 100 * S_ORIG$test_acc, lty = 2, col = INK2)
    segments(100 * r$lo, yy, 100 * r$hi, yy, lwd = 3, col = adjustcolor(ENG_COL[r$engine], 0.45))
    points(100 * r$train_acc, yy, pch = 5, cex = 1.2, col = INK2, lwd = 1.5)
    points(100 * r$test_acc, yy, pch = 21, bg = ENG_COL[r$engine], col = "white", cex = 2.2, lwd = 2)
    text(100 * r$test_acc, yy, sprintf("%.1f", 100 * r$test_acc), pos = 3, offset = 0.8,
         cex = 0.8, font = 2, col = INK)
    axis(2, yy, r$engine, tick = FALSE, cex.axis = 0.8)
    legend("topright", c("test accuracy", "95% interval", "training accuracy"),
           pch = c(19, NA, 5), lty = c(NA, 1, NA), lwd = c(NA, 3, 1.5),
           col = c(INK, adjustcolor(INK, 0.45), INK2), bty = "n", cex = 0.78)
  })

  output$test_table <- renderTable({
    r <- S_RES
    data.frame(Engine = r$engine, `PCs used` = r$pcs,
               Training = pct(r$train_acc),
               Test = paste0(pct(r$test_acc), "  (", pct(r$lo, 0), "-", pct(r$hi, 0), ")"),
               `p vs 1` = ifelse(is.na(r$p_vs_original), "", sprintf("%.3f", r$p_vs_original)),
               check.names = FALSE)
  }, striped = TRUE, bordered = TRUE, spacing = "s")

  output$confusion_pair <- renderPlot({
    e <- input$cmp_engine; req(e)
    par(mfrow = c(1, 2))
    for (nm in c(S_ORIG$engine, e)) {
      M <- unclass(table(factor(study$yte, names(CAT_COL)), factor(study$preds[, nm], names(CAT_COL))))
      heat_table(M, main = paste0(nm, "  (", pct(mean(study$preds[, nm] == study$yte)), ")"),
                 xlab = "Predicted", ylab = "True category", zlim = c(0, 100))
    }
  })

  flips <- reactive({
    e <- input$cmp_engine; req(e)
    old <- study$preds[, S_ORIG$engine]; new <- study$preds[, e]
    ro <- old == study$yte; rn <- new == study$yte
    list(old = old, new = new,
         counts = c("Both right" = sum(ro & rn), "Fixed by new" = sum(!ro & rn),
                    "Broken by new" = sum(ro & !rn), "Both wrong" = sum(!ro & !rn)),
         fixed = which(!ro & rn), broken = which(ro & !rn))
  })

  output$agree_text <- renderText({
    f <- flips(); e <- input$cmp_engine
    p <- S_RES$p_vs_original[S_RES$engine == e]
    sprintf("engine %s fixes %d test photos and breaks %d (McNemar p = %.3f); the other %d get the same verdict from both engines.",
            substr(e, 1, 1), f$counts[["Fixed by new"]], f$counts[["Broken by new"]], p,
            f$counts[["Both right"]] + f$counts[["Both wrong"]])
  })

  output$agree_plot <- renderPlot({
    f <- flips()
    base_plot_setup(mar = c(4.2, 7.5, 2.2, 3))
    bp <- barplot(rev(f$counts), horiz = TRUE, las = 1, border = NA,
                  col = rev(c("#bdbdbd", "#70483C", "#F9C63D", "#7a7a7a")),
                  xlab = "Test photos", main = "Original vs chosen engine",
                  xlim = c(0, max(f$counts) * 1.15), cex.names = 0.85)
    text(rev(f$counts), bp, rev(f$counts), pos = 4, cex = 0.85, col = INK, xpd = TRUE)
  })

  output$flip_examples <- renderPlot({
    f <- flips()
    set.seed(1)
    pick <- function(v) if (length(v) > 6) sort(sample(v, 6)) else v
    rows <- list(pick(f$fixed), pick(f$broken))
    par(mfrow = c(2, 6), mar = c(0.3, 0.3, 3.8, 0.3))
    for (r in 1:2) {
      v <- rows[[r]]
      for (j in 1:6) {
        if (j > length(v)) { plot.new(); next }
        i <- v[j]
        plot_shoe(read_shoe(file.path(PCA_DIR, "shoes", sprintf("%04d.png", study$test_id[i]))),
                  main = paste0(if (r == 1) "FIXED" else "BROKEN", "  id ", study$test_id[i],
                                "\ntrue: ", study$yte[i], "\n", f$old[i], " → ", f$new[i]))
      }
    }
  })
})
}, envir = .pca_env)
pca_ui      <- .pca_env$pca_ui
pca_server  <- .pca_env$pca_server
pca_preview <- .pca_env$pca_preview
