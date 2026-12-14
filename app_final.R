# Community Capitals Index - Shiny app (multi-state)

library(shiny)
library(leaflet)
library(maps)
library(ggplot2)
library(ggrepel)
library(DT)        # searchable, sortable results table with download buttons (County Lookup)

# ==============================================================================
# "Understanding PCA" walkthrough (Methodology > Understanding PCA subtab)
# A step-by-step, plain-language explanation of PCA and biplots using the
# Human capital measures for Vermont counties. Everything here is prefixed
# pcaw_ so it can't clash with the rest of the app.
# ==============================================================================

# ---- Defaults ----------------------------------------------------------------
pcaw_default_vars <- c("bach_plus", "hs_or_higher", "hs_only", "lfp", "employed",
                       "pop_18_64", "dropout_16_19", "uninsured_18_64", "uninsured")

pcaw_default_labels <- c(bach_plus = "Bachelor's+", hs_or_higher = "HS or higher",
                         hs_only = "HS only", lfp = "Labor force participation",
                         employed = "Employed", pop_18_64 = "Age 18-64",
                         dropout_16_19 = "Dropouts 16-19",
                         uninsured_18_64 = "Uninsured 18-64",
                         uninsured = "Uninsured (all ages)")

pcaw_cols <- c(blue = "#257de0", orange = "#f47230", green = "#00a888",
               dark_orange = "#993c1d")

pcaw_theme <- function(base_size = 14) {
  theme_minimal(base_size = base_size) +
    theme(panel.grid.minor = element_blank(),
          plot.title = element_text(face = "bold", size = rel(1.05)),
          plot.caption = element_text(size = rel(0.85), hjust = 0, colour = "grey25"),
          legend.position = "top",
          plot.title.position = "plot", plot.caption.position = "plot")
}

pcaw_zero_lines <- function() {
  list(geom_hline(yintercept = 0, colour = "grey85"),
       geom_vline(xintercept = 0, colour = "grey85"))
}

# ---- Small formatting helpers ------------------------------------------------
pcaw_wrap <- function(x, w = 50) {
  if (is.null(x)) return(NULL)
  paste(strwrap(x, w), collapse = "\n")
}
pcaw_pct  <- function(x, d = 0) paste0(formatC(100 * x, format = "f", digits = d), "%")
pcaw_val  <- function(x, d = 1) paste0(formatC(x, format = "f", digits = d), "%")
pcaw_num  <- function(x, d = 2) formatC(x, format = "f", digits = d)
pcaw_snum <- function(x, d = 2) ifelse(x >= 0, paste0("+", pcaw_num(x, d)), pcaw_num(x, d))
pcaw_list <- function(x) {
  x <- paste0("<b>", x, "</b>")
  if (length(x) <= 1) return(x)
  paste0(paste(x[-length(x)], collapse = ", "), " and ", x[length(x)])
}

# ==============================================================================
# Computation (no Shiny here, so it can be tested on its own)
# ==============================================================================
pcaw_compute <- function(data, state = "Vermont", vars = pcaw_default_vars,
                         var_labels = pcaw_default_labels,
                         two_vars = c("bach_plus", "hs_or_higher"),
                         threshold = 0.80) {
  st_col <- if ("state" %in% names(data)) "state" else "State"
  d <- as.data.frame(data[data[[st_col]] == state, , drop = FALSE])
  if (nrow(d) < 3) stop("Fewer than 3 counties found for ", state)
  miss <- setdiff(vars, names(d))
  if (length(miss)) stop("Missing columns: ", paste(miss, collapse = ", "))
  
  lab <- sub(" County(,.*)?$", "", d$County)
  num <- as.data.frame(lapply(d[, vars, drop = FALSE], function(x) {
    x <- suppressWarnings(as.numeric(x))
    x[is.na(x)] <- median(x, na.rm = TRUE)     # same rule as the rest of the app
    x
  }))
  if (anyNA(num)) stop("A PCA measure is blank for every county in ", state)
  # Show everything as percentages, whether stored as 0-1 or 0-100
  # (standardizing removes the difference, so the PCA itself is unaffected)
  pct <- as.data.frame(lapply(num, function(v) if (max(v) <= 1) v * 100 else v))
  names(pct) <- vars
  nice <- var_labels[vars]
  
  # PCA signs are arbitrary. Flip each component so its biggest loading is positive.
  orient <- function(p) {
    s <- apply(p$rotation, 2, function(v) sign(v[which.max(abs(v))]))
    p$rotation <- sweep(p$rotation, 2, s, `*`)
    p$x <- sweep(p$x, 2, s, `*`)
    p
  }
  
  # ---- Two-measure version (steps 2-5) ----
  X2 <- scale(pct[, two_vars])
  p2 <- prcomp(X2)
  # Fixed orientation: PC1 rises with the first measure, PC2 with the second
  if (p2$rotation[1, 1] < 0) { p2$rotation[, 1] <- -p2$rotation[, 1]; p2$x[, 1] <- -p2$x[, 1] }
  if (p2$rotation[2, 2] < 0) { p2$rotation[, 2] <- -p2$rotation[, 2]; p2$x[, 2] <- -p2$x[, 2] }
  ve2 <- p2$sdev^2 / sum(p2$sdev^2)
  lim2 <- max(abs(X2), abs(p2$x)) * 1.25
  
  # ---- All measures ----
  Z   <- scale(pct)
  pca <- orient(prcomp(pct, center = TRUE, scale. = TRUE))
  ve  <- pca$sdev^2 / sum(pca$sdev^2)
  n_keep <- which(cumsum(ve) >= threshold - 1e-9)[1]
  
  S <- data.frame(x = pca$x[, 1], y = pca$x[, 2], lab = lab)
  
  # Arrows: each measure's correlation with PC1 and PC2, stretched to fit the map
  A <- data.frame(feature = vars,
                  x = pca$rotation[, 1] * pca$sdev[1],
                  y = pca$rotation[, 2] * pca$sdev[2])
  A$lab <- nice[A$feature]
  A$len <- sqrt(A$x^2 + A$y^2)
  mult  <- 0.85 * max(abs(c(S$x, S$y))) / max(A$len)
  A$bx  <- A$x * mult
  A$by  <- A$y * mult
  # Same limits on all biplot steps so they line up; includes the "perfect fit" circle
  blim <- max(abs(c(S$x, S$y, A$bx, A$by)), mult) * 1.15
  
  list(state = state, lab = lab, vars = vars, nice = nice, pct = pct, Z = Z,
       two_vars = two_vars, X2 = X2, p2 = p2, ve2 = ve2, lim2 = lim2,
       pca = pca, ve = ve, n_keep = n_keep, threshold = threshold,
       S = S, A = A, mult = mult, blim = blim)
}

# Measures that matter most for component k (largest absolute loadings)
pcaw_top <- function(res, k, n = 3, cutoff = 0.25) {
  r <- res$pca$rotation[, k]
  o <- order(abs(r), decreasing = TRUE)
  big <- o[abs(r[o]) >= cutoff]
  if (length(big) < 2) big <- o[1:min(n, length(o))]
  list(pos = unname(res$nice[names(r)[big][r[big] > 0]]),
       neg = unname(res$nice[names(r)[big][r[big] < 0]]))
}

# ==============================================================================
# Plots
# ==============================================================================

# ---- Intro: standardizing ----
pcaw_plot_standardize <- function(res, bs = 14) {
  tv <- res$two_vars
  long <- do.call(rbind, lapply(tv, function(v) {
    raw <- res$pct[[v]]; z <- as.numeric(scale(raw))
    rbind(data.frame(var = res$nice[[v]], panel = "Original (% of people)", val = raw,
                     avg = mean(raw), lab = res$lab),
          data.frame(var = res$nice[[v]], panel = "Standardized (typical gaps)",
                     val = z, avg = 0, lab = res$lab))
  }))
  long$var <- factor(long$var, levels = rev(res$nice[tv]))
  long$panel <- factor(long$panel, levels = unique(long$panel))
  # Label only the highest and lowest county for each measure
  ends <- do.call(rbind, lapply(split(long, list(long$var, long$panel)), function(g)
    g[c(which.min(g$val), which.max(g$val)), ]))
  avg <- unique(long[, c("var", "panel", "avg")])
  
  ggplot(long, aes(val, var)) +
    geom_point(data = avg, aes(avg, var), shape = 124, size = 11, colour = "grey45") +
    geom_point(colour = pcaw_cols[["blue"]], size = 3.2, alpha = 0.75) +
    geom_text_repel(data = ends, aes(label = lab), size = 3.3, colour = "grey30",
                    nudge_y = 0.3, direction = "x", seed = 1, segment.colour = "grey70") +
    facet_wrap(~panel, scales = "free_x") +
    labs(x = NULL, y = NULL, title = "Same counties, same order, new ruler",
         caption = pcaw_wrap("Grey tick = the average county. Each dot is one county. Only the highest and lowest counties are labelled.", 68)) +
    pcaw_theme(bs) +
    theme(panel.spacing = unit(2, "lines"), strip.text = element_text(face = "bold"))
}

# ---- Steps 2-5: the idea with two measures ----
pcaw_scatter2 <- function(res, d, xl, yl, bs) {
  lim <- res$lim2
  ggplot(d, aes(x, y)) + pcaw_zero_lines() +
    geom_point(colour = pcaw_cols[["blue"]], size = 3.5) +
    geom_text_repel(aes(label = lab), size = 3.6, colour = "grey30",
                    seed = 1, min.segment.length = 0.3) +
    coord_equal(xlim = c(-lim, lim), ylim = c(-lim, lim)) +
    labs(x = xl, y = yl) +
    pcaw_theme(bs)
}

pcaw_pc_arrows <- function(arr) {
  list(
    geom_segment(data = arr, aes(x = -xend, y = -yend, xend = xend, yend = yend, colour = pc),
                 inherit.aes = FALSE, linewidth = 1.4,
                 arrow = arrow(length = unit(0.25, "cm"), ends = "both")),
    geom_text(data = arr, aes(x = xend * 1.18, y = yend * 1.18, label = pc, colour = pc),
              inherit.aes = FALSE, fontface = "bold", size = 5.5),
    scale_colour_manual(values = c(PC1 = pcaw_cols[["orange"]], PC2 = pcaw_cols[["green"]]),
                        guide = "none")
  )
}

pcaw_axis_labels <- function(res) {
  c(paste(res$nice[[res$two_vars[1]]], "(standardized)"),
    paste(res$nice[[res$two_vars[2]]], "(standardized)"))
}

pcaw_plot_s1 <- function(res, bs = 14) {
  al <- pcaw_axis_labels(res)
  pts <- data.frame(x = res$X2[, 1], y = res$X2[, 2], lab = res$lab)
  pcaw_scatter2(res, pts, al[1], al[2], bs) +
    labs(title = sprintf("%s and %s rise together",
                         res$nice[[res$two_vars[1]]], res$nice[[res$two_vars[2]]]))
}

pcaw_plot_s2 <- function(res, bs = 14) {
  al <- pcaw_axis_labels(res)
  pts <- data.frame(x = res$X2[, 1], y = res$X2[, 2], lab = res$lab)
  sd2 <- res$p2$sdev
  arr <- data.frame(pc = c("PC1", "PC2"),
                    xend = res$p2$rotation[1, ] * sd2 * 2,
                    yend = res$p2$rotation[2, ] * sd2 * 2)
  pcaw_scatter2(res, pts, al[1], al[2], bs) + pcaw_pc_arrows(arr) +
    labs(title = "PC1 follows the direction where counties differ most")
}

pcaw_plot_s3 <- function(res, bs = 14) {
  rot <- data.frame(x = res$p2$x[, 1], y = res$p2$x[, 2], lab = res$lab)
  sd2 <- res$p2$sdev
  arr <- data.frame(pc = c("PC1", "PC2"), xend = c(sd2[1] * 2, 0), yend = c(0, sd2[2] * 2))
  pcaw_scatter2(res, rot, "PC1", "PC2", bs) + pcaw_pc_arrows(arr) +
    labs(title = "Rotate the axes so PC1 lies flat")
}

pcaw_plot_s4 <- function(res, bs = 14) {
  lim <- res$lim2
  rot <- data.frame(x = res$p2$x[, 1], y = res$p2$x[, 2], lab = res$lab)
  # Alternate labels above and below the line so they don't collide
  rot$ny <- c(1, -1, 2, -2)[(rank(rot$x, ties.method = "first") - 1) %% 4 + 1] * lim / 5
  ggplot(rot) +
    geom_hline(yintercept = 0, colour = "grey80") +
    geom_point(aes(x, y), colour = pcaw_cols[["blue"]], alpha = 0.2, size = 3.5) +
    geom_segment(aes(x = x, y = y, xend = x, yend = 0), colour = pcaw_cols[["orange"]], alpha = 0.6) +
    geom_point(aes(x, 0), colour = pcaw_cols[["blue"]], size = 3.5) +
    geom_text_repel(aes(x, 0, label = lab), nudge_y = rot$ny, direction = "x",
                    size = 3.4, colour = "grey30", seed = 1, segment.colour = "grey75") +
    coord_equal(xlim = c(-lim, lim), ylim = c(-lim, lim)) +
    labs(x = "PC1 score", y = NULL,
         title = "Drop PC2 and each county becomes one number") +
    pcaw_theme(bs) +
    theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank())
}

# ---- Step 6: scree plot ----
pcaw_plot_scree <- function(res, bs = 14) {
  ve <- res$ve
  lv <- paste0("PC", seq_along(ve))
  sc <- data.frame(pc = factor(lv, levels = lv), var = ve, cum = cumsum(ve))
  nk <- res$n_keep
  ggplot(sc, aes(pc)) +
    geom_col(aes(y = var), fill = pcaw_cols[["blue"]], width = 0.6) +
    geom_text(aes(y = var, label = pcaw_pct(var)), vjust = -0.5, size = 3.4, colour = "grey25") +
    geom_line(aes(y = cum, group = 1), colour = pcaw_cols[["orange"]], linewidth = 1.2) +
    geom_point(aes(y = cum), colour = pcaw_cols[["orange"]], size = 3) +
    annotate("label", x = nk, y = sc$cum[nk], label = paste("Running total:", pcaw_pct(sc$cum[nk])),
             hjust = -0.12, vjust = 1.3, size = 3.6, colour = pcaw_cols[["dark_orange"]],
             label.size = 0, fill = "white") +
    geom_hline(yintercept = res$threshold, linetype = "dashed", colour = "grey40") +
    annotate("text", x = nrow(sc) + 0.4, y = res$threshold, label = pcaw_pct(res$threshold),
             vjust = -0.6, hjust = 1, colour = "grey40") +
    scale_y_continuous(labels = function(x) pcaw_pct(x), limits = c(0, 1.02)) +
    labs(x = NULL, y = "Share of the differences between counties",
         title = sprintf("%d components capture %s of the variation", nk, pcaw_pct(sc$cum[nk])),
         caption = "Blue bars: what each component adds.  Orange line: running total.") +
    pcaw_theme(bs)
}

# ---- Step 7: loadings, PC1 and PC2 ----
pcaw_plot_loadings <- function(res, pc_names, bs = 14) {
  r <- res$pca$rotation
  L <- data.frame(feature = res$nice[rownames(r)], PC1 = r[, 1], PC2 = r[, 2])
  L <- L[order(abs(L$PC1), decreasing = TRUE), ]
  Ll <- rbind(data.frame(feature = L$feature, pc = "PC1", loading = L$PC1),
              data.frame(feature = L$feature, pc = "PC2", loading = L$PC2))
  Ll$feature <- factor(Ll$feature, levels = rev(L$feature))
  ggplot(Ll, aes(loading, feature, fill = pc)) +
    geom_vline(xintercept = 0, colour = "grey50") +
    geom_col(position = position_dodge(width = 0.75), width = 0.7) +
    scale_fill_manual(values = c(PC1 = pcaw_cols[["blue"]], PC2 = pcaw_cols[["orange"]]),
                      name = NULL) +
    scale_x_continuous(limits = c(-1, 1) * max(0.6, max(abs(Ll$loading)) * 1.05)) +
    annotate("text", x = -Inf, y = Inf, label = "< pulls score negative",
             hjust = -0.05, vjust = -0.6, size = 3.3, colour = "grey40") +
    annotate("text", x = Inf, y = Inf, label = "pushes score positive >",
             hjust = 1.05, vjust = -0.6, size = 3.3, colour = "grey40") +
    coord_cartesian(clip = "off") +
    labs(x = "Loading (weight in the recipe)", y = NULL,
         title = pcaw_wrap(sprintf("PC1 is about %s. PC2 is about %s.", pc_names[1], pc_names[2]))) +
    pcaw_theme(bs) +
    theme(legend.box.margin = margin(b = 12))
}

# ---- Step 8: loadings heat map, PC1-PC4 ----
pcaw_plot_heatmap <- function(res, n_pc = 4, bs = 14) {
  n_pc <- min(n_pc, ncol(res$pca$rotation))
  r <- res$pca$rotation[, 1:n_pc, drop = FALSE]
  ord <- order(r[, 1])
  df <- data.frame(feature = rep(res$nice[rownames(r)], n_pc),
                   pc = rep(sprintf("PC%d\n(%s)", 1:n_pc, pcaw_pct(res$ve[1:n_pc])),
                            each = nrow(r)),
                   loading = as.vector(r))
  df$feature <- factor(df$feature, levels = res$nice[rownames(r)][ord])
  m <- max(abs(df$loading))
  ggplot(df, aes(pc, feature, fill = loading)) +
    geom_tile(colour = "white", linewidth = 1.5) +
    geom_text(aes(label = pcaw_num(loading), fontface = ifelse(abs(loading) >= 0.3, "bold", "plain"),
                  colour = abs(loading) >= 0.6 * m), size = 4) +
    scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey15"), guide = "none") +
    scale_fill_gradient2(low = pcaw_cols[["orange"]], mid = "grey96", high = pcaw_cols[["blue"]],
                         midpoint = 0, limits = c(-m, m), name = "Loading") +
    scale_x_discrete(position = "top") +
    labs(x = NULL, y = NULL,
         title = pcaw_wrap("Read down a column to see what each component is made of"),
         caption = pcaw_wrap("Blue = higher values push the score up. Orange = higher values push it down. Bold = loadings of 0.3 or more in size.", 68)) +
    pcaw_theme(bs) +
    theme(panel.grid = element_blank(), legend.position = "none",
          axis.text.x = element_text(face = "bold"))
}

# ---- Step 9: how a county's score is built ----
pcaw_contrib <- function(res, county, k) {
  i <- match(county, res$lab)
  z <- res$Z[i, ]
  w <- res$pca$rotation[, k]
  data.frame(feature = res$nice[names(w)], value = unlist(res$pct[i, names(w)]),
             avg = colMeans(res$pct)[names(w)], z = z[names(w)], w = w,
             contrib = z[names(w)] * w, stringsAsFactors = FALSE)
}

pcaw_plot_score <- function(res, county, k = 1, bs = 14) {
  cd <- pcaw_contrib(res, county, k)
  cd <- cd[order(abs(cd$contrib), decreasing = TRUE), ]
  cd$end   <- cumsum(cd$contrib)
  cd$start <- cd$end - cd$contrib
  total <- sum(cd$contrib)
  n <- nrow(cd)
  cd$ypos <- rev(seq_len(n)) + 1
  cd$dir <- ifelse(cd$contrib >= 0, "Pushes score up", "Pulls score down")
  tot <- data.frame(start = 0, end = total, ypos = 1)
  levs <- c("Total score", rev(cd$feature))
  rng <- range(c(0, cd$start, cd$end)); pad <- diff(rng) * 0.18
  
  ggplot() +
    geom_vline(xintercept = 0, colour = "grey50") +
    geom_segment(data = cd[-n, ], aes(x = end, xend = end, y = ypos - 0.35, yend = ypos - 0.65),
                 colour = "grey60", linewidth = 0.4) +
    geom_rect(data = cd, aes(xmin = start, xmax = end, ymin = ypos - 0.35, ymax = ypos + 0.35,
                             fill = dir)) +
    geom_text(data = cd, aes(x = pmax(start, end), y = ypos, label = pcaw_snum(contrib)),
              hjust = -0.15, size = 3.5, colour = "grey25") +
    geom_rect(data = tot, aes(xmin = start, xmax = end, ymin = ypos - 0.35, ymax = ypos + 0.35),
              fill = "grey30") +
    geom_text(data = tot, aes(x = pmax(start, end), y = ypos, label = pcaw_snum(end)),
              hjust = -0.15, size = 3.8, fontface = "bold") +
    scale_y_continuous(breaks = seq_along(levs), labels = levs, expand = expansion(add = 0.5)) +
    scale_x_continuous(limits = c(rng[1] - pad * 0.3, rng[2] + pad)) +
    scale_fill_manual(values = c(`Pushes score up` = pcaw_cols[["blue"]],
                                 `Pulls score down` = pcaw_cols[["orange"]]),
                      limits = c("Pushes score up", "Pulls score down"), drop = FALSE, name = NULL) +
    labs(x = sprintf("Running total of %s's PC%d score", county, k), y = NULL,
         title = pcaw_wrap(sprintf("%s's PC%d score, one measure at a time", county, k))) +
    pcaw_theme(bs) +
    theme(panel.grid.major.y = element_blank())
}

# ---- Step 10: counties on PC1 and PC2 ----
pcaw_axes <- function(res) {
  labs(x = sprintf("PC1 (%s of variation)", pcaw_pct(res$ve[1])),
       y = sprintf("PC2 (%s)", pcaw_pct(res$ve[2])))
}

pcaw_county_layer <- function(res) {
  list(geom_point(data = res$S, aes(x, y), colour = pcaw_cols[["blue"]], size = 3.5),
       geom_text_repel(data = res$S, aes(x, y, label = lab), size = 3.8,
                       colour = "grey20", seed = 2, box.padding = 0.4))
}

pcaw_plot_map <- function(res, bs = 14) {
  S <- res$S
  ggplot() + pcaw_zero_lines() + pcaw_county_layer(res) + pcaw_axes(res) +
    coord_equal() +
    labs(title = pcaw_wrap(sprintf("%s and %s sit at opposite ends of PC1",
                                   S$lab[which.max(S$x)], S$lab[which.min(S$x)]))) +
    pcaw_theme(bs)
}

# ---- Steps 11-13: biplot build-up ----
pcaw_frame <- function(res) {
  coord_equal(xlim = c(-res$blim, res$blim), ylim = c(-res$blim, res$blim))
}
pcaw_arrow <- function() arrow(length = unit(0.22, "cm"))

pcaw_plot_b1 <- function(res, bs = 14) {
  ggplot() + pcaw_zero_lines() + pcaw_county_layer(res) + pcaw_frame(res) + pcaw_axes(res) +
    labs(title = "A biplot starts with the counties") +
    pcaw_theme(bs)
}

pcaw_projection <- function(res, target) {
  ta <- res$A[res$A$feature == target, ]
  u  <- c(ta$x, ta$y) / ta$len
  proj <- res$S$x * u[1] + res$S$y * u[2]
  vals <- res$pct[[target]]
  list(ta = ta, u = u, proj = proj, vals = vals,
       rank = rank(-vals, ties.method = "min"))
}

pcaw_plot_b2 <- function(res, target, show_all = FALSE, bs = 14) {
  S <- res$S; blim <- res$blim
  pj <- pcaw_projection(res, target)
  u <- pj$u; ta <- pj$ta
  pick <- if (show_all) seq_len(nrow(S)) else c(which.max(pj$proj), which.min(pj$proj))
  ends <- c(which.max(pj$proj), which.min(pj$proj))
  Fp <- data.frame(x = S$x[pick], y = S$y[pick], lab = S$lab[pick],
                   fx = pj$proj[pick] * u[1], fy = pj$proj[pick] * u[2])
  caption_txt <- paste(sprintf("%s: %s (rank %d of %d)", S$lab[ends], pcaw_val(pj$vals[ends]),
                               pj$rank[ends], nrow(S)), collapse = "      ")
  axis_line <- data.frame(x = -2 * blim * u[1], y = -2 * blim * u[2],
                          xend = 2 * blim * u[1], yend = 2 * blim * u[2])
  
  ggplot() + pcaw_zero_lines() +
    geom_segment(data = axis_line, aes(x, y, xend = xend, yend = yend),
                 colour = pcaw_cols[["orange"]], linetype = "dotted", linewidth = 0.8) +
    geom_point(data = S, aes(x, y), colour = pcaw_cols[["blue"]], size = 3.5, alpha = 0.3) +
    geom_segment(data = Fp, aes(x, y, xend = fx, yend = fy), linetype = "dashed", colour = "grey30") +
    geom_point(data = Fp, aes(fx, fy), shape = 4, size = 3.5, stroke = 1.5) +
    geom_point(data = Fp, aes(x, y), colour = pcaw_cols[["blue"]], size = 4.5) +
    geom_text_repel(data = Fp, aes(x, y, label = lab), size = if (show_all) 3.4 else 4,
                    colour = "grey20", seed = 3, box.padding = 0.5) +
    geom_segment(data = ta, aes(x = 0, y = 0, xend = bx, yend = by),
                 colour = pcaw_cols[["orange"]], linewidth = 1.6, arrow = pcaw_arrow()) +
    geom_label(data = ta, aes(bx, by, label = lab), colour = pcaw_cols[["dark_orange"]],
               fontface = "bold", size = 4.4, vjust = -0.5, label.size = 0, fill = "white") +
    pcaw_frame(res) + pcaw_axes(res) +
    labs(title = pcaw_wrap(sprintf("The %s arrow points toward higher values", ta$lab)),
         caption = caption_txt) +
    pcaw_theme(bs)
}

pcaw_plot_b3 <- function(res, circle = TRUE, highlight = "None", bs = 14) {
  A <- res$A
  A$hl <- if (highlight == "None") TRUE else A$feature == highlight
  circ <- data.frame(t = seq(0, 2 * pi, length.out = 200))
  circ$x <- res$mult * cos(circ$t); circ$y <- res$mult * sin(circ$t)
  ggplot() + pcaw_zero_lines() +
    (if (circle) geom_path(data = circ, aes(x, y), colour = "grey70", linetype = "dashed")) +
    pcaw_county_layer(res) +
    geom_segment(data = A, aes(x = 0, y = 0, xend = bx, yend = by, alpha = hl, linewidth = hl),
                 colour = pcaw_cols[["orange"]], arrow = pcaw_arrow()) +
    geom_label_repel(data = A, aes(bx, by, label = lab, alpha = hl), size = 3.6,
                     colour = pcaw_cols[["dark_orange"]], fontface = "bold", seed = 1,
                     fill = "white", label.size = 0, label.padding = 0.12,
                     min.segment.length = 0.2, max.overlaps = Inf) +
    scale_alpha_manual(values = c(`TRUE` = 1, `FALSE` = 0.2), guide = "none") +
    scale_linewidth_manual(values = c(`TRUE` = if (highlight == "None") 1 else 1.8, `FALSE` = 0.8),
                           guide = "none") +
    pcaw_frame(res) + pcaw_axes(res) +
    labs(title = sprintf("All %d measures at once", nrow(A)),
         caption = if (circle) pcaw_wrap("Dashed circle = perfect fit. An arrow that reaches it is shown completely by this two-number map.", 68) else NULL) +
    pcaw_theme(bs)
}

# Arrow-angle facts for the text on the last biplot step
pcaw_angle_facts <- function(res) {
  A <- res$A; R <- cor(res$pct)
  pr <- t(combn(nrow(A), 2))
  cosang <- (A$x[pr[, 1]] * A$x[pr[, 2]] + A$y[pr[, 1]] * A$y[pr[, 2]]) /
    (A$len[pr[, 1]] * A$len[pr[, 2]])
  # only pairs where both arrows are reasonably long (well shown on the map)
  ok <- A$len[pr[, 1]] > 0.6 & A$len[pr[, 2]] > 0.6
  if (sum(ok) < 3) ok <- rep(TRUE, nrow(pr))
  idx <- which(ok)
  f <- function(i) list(a = A$lab[pr[i, 1]], b = A$lab[pr[i, 2]],
                        deg = acos(pmin(1, pmax(-1, cosang[i]))) * 180 / pi,
                        r = R[A$feature[pr[i, 1]], A$feature[pr[i, 2]]])
  list(same = f(idx[which.max(cosang[idx])]),
       opp  = f(idx[which.min(cosang[idx])]),
       right = f(idx[which.min(abs(cosang[idx]))]))
}

# ==============================================================================
# UI
# ==============================================================================
pcaw_css <- "
.pcaw h3 { margin-top: 4px; }
.pcaw .pcaw-text { font-size: 15px; line-height: 1.55; }
.pcaw .pcaw-text p { margin-bottom: 10px; }
.pcaw .pcaw-box { border-left: 4px solid; border-radius: 4px; padding: 10px 14px; margin: 12px 0; }
.pcaw .pcaw-key    { border-color: #257de0; background: #eef5fd; }
.pcaw .pcaw-notice { border-color: #00a888; background: #eaf8f5; }
.pcaw .pcaw-try    { border-color: #f47230; background: #fef3ec; }
.pcaw .pcaw-box-title { font-weight: 700; font-size: 15px; color: #1f2a2e; margin-bottom: 4px; }
.pcaw .pcaw-nav { margin-top: 18px; padding-top: 12px; border-top: 1px solid #ddd; }
.pcaw .pcaw-progress { color: #666; padding-top: 7px; }
.pcaw .nav-stacked > li.navbar-brand, .pcaw .nav-pills .navbar-brand { font-size: 13px;
       font-weight: 700; color: #555; padding: 12px 10px 4px; float: none; height: auto; }
.pcaw table { font-size: 13px; }
"

# One step = plot on the left, explanation on the right
pcaw_step <- function(ns, id, title, plot_height = "480px", controls = NULL, below = NULL,
                      plot = TRUE) {
  text <- div(class = "pcaw-text", uiOutput(ns(paste0("txt_", id))))
  # A step with no chart, controls or table (the cheat sheet) gets one full-width
  # column, so there is no empty space where a chart would go
  if (!plot && is.null(controls) && is.null(below)) {
    return(tabPanel(title, value = id, h3(title),
                    fluidRow(column(12, div(style = "max-width:860px;", text)))))
  }
  tabPanel(
    title, value = id,
    h3(title),
    fluidRow(
      column(7,
             controls,
             if (plot) plotOutput(ns(paste0("plot_", id)), height = plot_height),
             below),
      column(5, text)
    )
  )
}

pcaw_steps <- c("intro", "std", "s1", "s2", "s3", "s4", "scree", "load", "heat",
                "score", "map", "b1", "b2", "b3", "recap")

pcaWalkthroughUI <- function(id) {
  ns <- NS(id)
  div(class = "pcaw",
      tags$style(HTML(pcaw_css)),
      navlistPanel(
        id = ns("steps"), widths = c(3, 9), well = FALSE,
        "Part 1: Why PCA?",
        pcaw_step(ns, "intro", "1. Too many numbers at once", plot = FALSE,
                  below = div(style = "overflow-x:auto;", tableOutput(ns("tbl_intro")))),
        pcaw_step(ns, "std", "2. Put every measure on the same scale", plot_height = "360px"),
        "Part 2: The idea, with two measures",
        pcaw_step(ns, "s1", "3. Two measures that rise together"),
        pcaw_step(ns, "s2", "4. Find the direction of most spread"),
        pcaw_step(ns, "s3", "5. Turn the picture"),
        pcaw_step(ns, "s4", "6. Keep one number per county"),
        "Part 3: All nine measures",
        pcaw_step(ns, "scree", "7. How many components to keep?", plot_height = "420px"),
        pcaw_step(ns, "load", "8. Loadings: what is PC1 made of?", plot_height = "460px"),
        pcaw_step(ns, "heat", "9. Loadings for PC1 to PC4", plot_height = "460px",
                  below = downloadLink(ns("dl_loadings"), "Download all loadings (CSV)")),
        pcaw_step(ns, "score", "10. How a county's score is built", plot_height = "440px",
                  controls = fluidRow(
                    column(6, selectInput(ns("score_county"), "County", choices = NULL)),
                    column(6, radioButtons(ns("score_pc"), "Component",
                                           choices = c("PC1" = 1, "PC2" = 2, "PC3" = 3),
                                           inline = TRUE))),
                  below = div(style = "overflow-x:auto;", tableOutput(ns("tbl_score")))),
        pcaw_step(ns, "map", "11. Every county on one map", plot_height = "480px"),
        "Part 4: Reading a biplot",
        pcaw_step(ns, "b1", "12. Start with the counties", plot_height = "540px"),
        pcaw_step(ns, "b2", "13. Add one arrow", plot_height = "560px",
                  controls = fluidRow(
                    column(7, selectInput(ns("b2_var"), "Measure", choices = NULL)),
                    column(5, br(), checkboxInput(ns("b2_all"), "Show every county's position", FALSE))),
                  below = div(style = "overflow-x:auto;", tableOutput(ns("tbl_b2")))),
        pcaw_step(ns, "b3", "14. All the arrows at once", plot_height = "560px",
                  controls = fluidRow(
                    column(7, selectInput(ns("b3_hl"), "Highlight one measure", choices = NULL)),
                    column(5, br(), checkboxInput(ns("b3_circle"), "Show the 'perfect fit' circle", TRUE)))),
        "Wrap-up",
        pcaw_step(ns, "recap", "15. Cheat sheet and cautions", plot = FALSE)
      ),
      fluidRow(column(9, offset = 3,
                      div(class = "pcaw-nav",
                          fluidRow(
                            column(4, actionButton(ns("prev"), "← Back", class = "btn-default")),
                            column(4, div(class = "pcaw-progress text-center", textOutput(ns("progress"), inline = TRUE))),
                            column(4, div(class = "text-right", actionButton(ns("nxt"), "Next →", class = "btn-primary")))
                          ))
      ))
  )
}

# ==============================================================================
# Text for each step
# ==============================================================================
pcaw_box <- function(type, title, ...) {
  div(class = paste("pcaw-box", paste0("pcaw-", type)),
      div(class = "pcaw-box-title", title), ...)
}
pcaw_P <- function(...) p(HTML(paste0(...)))

pcaw_text <- function(step, res, input, pc_names) {
  S <- res$S; nice <- res$nice; ve <- res$ve; n <- nrow(S); k <- length(res$vars)
  tv <- res$two_vars; v1 <- nice[[tv[1]]]; v2 <- nice[[tv[2]]]
  st <- res$state
  
  switch(step,
         
         intro = tagList(
           pcaw_P("We describe each ", st, " county's <b>human capital</b>, meaning the skills, health ",
                  "and work attachment of its people, with ", k, " measures: ",
                  pcaw_list(unname(nice)), ". For ", n, " counties that is a table of ",
                  n * k, " numbers (left)."),
           pcaw_P("Now try to answer a simple question from that table: <i>which counties are most alike?</i> ",
                  "You would have to compare every pair of counties on all ", k, " measures and hold all of ",
                  "those comparisons in your head. Nobody can do that well."),
           pcaw_P("The good news is that many of these measures move together. Counties with more college ",
                  "graduates also tend to have more high-school graduates and more people working. So the ",
                  k, " columns are not ", k, " separate stories. They repeat a smaller number of underlying ",
                  "stories."),
           pcaw_P("<b>Principal component analysis (PCA)</b> finds those underlying stories and ranks them by how ",
                  "much of the difference between counties each one explains. Then we can describe each county ",
                  "with two or three numbers instead of ", k, ", while losing as little information as possible."),
           pcaw_box("key", "An everyday comparison",
                    pcaw_P("Think about describing people's body size. Height, weight, shoe size and arm span all ",
                           "differ from person to person, but they mostly rise and fall together. One number for ",
                           "\"overall size\" captures most of it. A second number for \"slim versus stocky\" captures most ",
                           "of what is left. PCA does the same thing for counties.")),
           pcaw_box("notice", "What's coming",
                    pcaw_P("<b>Part 2</b> shows the idea with just two measures, where you can see every step. ",
                           "<b>Part 3</b> runs it on all ", k, " measures and shows what each new summary number is made of. ",
                           "<b>Part 4</b> shows how to read a <b>biplot</b>, the chart that puts counties and measures ",
                           "on one map. Use the <b>Next</b> button or the list on the left."))
         ),
         
         std = {
           i <- which.min(res$pct[[tv[2]]]); x <- res$pct[[tv[2]]]
           z <- (x[i] - mean(x)) / sd(x)
           r1 <- range(res$pct[[tv[1]]]); r2 <- range(x)
           tagList(
             pcaw_P("Before PCA can compare measures, they need a common ruler. In ", st, ", ",
                    "<b>", v1, "</b> ranges from ", pcaw_val(r1[1]), " to ", pcaw_val(r1[2]), " across counties, ",
                    "while <b>", v2, "</b> only ranges from ", pcaw_val(r2[1]), " to ", pcaw_val(r2[2]), ". ",
                    "If we used the raw numbers, ", v1, " would dominate simply because its numbers swing more."),
             pcaw_P("So we <b>standardize</b> every measure. For each county we ask: <i>how far is it from the ",
                    "average county, counted in typical gaps?</i> The typical gap (statisticians call it the ",
                    "<i>standard deviation</i>) is roughly how far a county usually sits from the average."),
             pcaw_P("Example: ", S$lab[i], "'s ", v2, " rate is ", pcaw_val(x[i]), ". The county average is ",
                    pcaw_val(mean(x)), " and the typical gap is ", pcaw_num(sd(x), 1), " points. So ",
                    S$lab[i], " sits ", pcaw_num(abs(z), 1), " typical gaps ", ifelse(z < 0, "below", "above"),
                    " average, and its standardized score is <b>", pcaw_snum(z, 1), "</b>."),
             pcaw_box("notice", "What to notice",
                      pcaw_P("In each row the dots keep the same order and the same relative spacing. Only the ruler ",
                             "changes. After standardizing, 0 means \"average\", +1 means one typical gap above, and ",
                             "&minus;2 means two typical gaps below, for every measure.")),
             pcaw_box("key", "Key idea",
                      pcaw_P("Standardizing gives every measure an equal vote. Without it, PCA would mostly follow ",
                             "whichever measure happens to have the biggest numbers."),
                      pcaw_P("It also means \"high\" and \"low\" are relative to ", st, " counties, not the nation."))
           )
         },
         
         s1 = {
           r <- cor(res$pct[[tv[1]]], res$pct[[tv[2]]])
           tagList(
             pcaw_P("Let's start with just two measures so we can see everything. Each dot is a county. ",
                    "It sits left-to-right by its standardized <b>", v1, "</b> and bottom-to-top by its ",
                    "standardized <b>", v2, "</b>. The grey cross marks the average county (0, 0)."),
             pcaw_P("The dots form a tilted cloud running from lower-left to upper-right. Counties with more ",
                    "college graduates tend to have more high-school graduates too. (The correlation is ",
                    pcaw_num(r), " on a scale where 1 is a perfect match and 0 means no relationship.)"),
             pcaw_P("Because the two measures move together, knowing one tells you a lot about the other. ",
                    "They partly <b>repeat the same information</b>. That repetition is exactly what PCA uses."),
             pcaw_box("notice", "What to notice",
                      pcaw_P("The cloud is long in one direction and thin in the other. If the dots made a round ",
                             "blob, there would be no shared direction to summarize and PCA would not help much.")),
             pcaw_box("try", "Ask yourself",
                      pcaw_P("If you could describe each county with only <i>one</i> number instead of two, which ",
                             "direction across this picture would you measure along?"))
           )
         },
         
         s2 = tagList(
           pcaw_P("Imagine pushing a long stick through the middle of the cloud and spinning it. At each angle, ",
                  "shine a light so that every county casts a shadow onto the stick. At some angles the shadows ",
                  "bunch together. At one angle they spread out the most. That direction is ",
                  "<b style='color:#c2521b'>PC1</b>, the <b>first principal component</b>."),
           pcaw_P("<b style='color:#00806a'>PC2</b> is drawn at a right angle to PC1. With only two measures there ",
                  "is nowhere else for it to go, so it picks up whatever PC1 missed."),
           pcaw_P("The arrow lengths show how much spread lies in each direction. PC1 covers <b>",
                  pcaw_pct(res$ve2[1]), "</b> of the differences between counties and PC2 covers the remaining <b>",
                  pcaw_pct(res$ve2[2]), "</b>."),
           pcaw_P("PC1 points up and to the right, so moving along it means <i>both</i> ", v1, " and ", v2,
                  " go up. You could call it \"overall education.\" PC2 points up and to the left: it contrasts the two, ",
                  "so counties high on PC2 have more high-school completion than their ", v1, " rate would suggest."),
           pcaw_box("key", "Key idea",
                    pcaw_P("A principal component is just a new direction through the data, a new axis, chosen so ",
                           "that it lines up with the biggest differences between counties."))
         ),
         
         s3 = {
           tagList(
             pcaw_P("Now turn the whole picture so that PC1 runs left-to-right and PC2 runs up-and-down, ",
                    "like turning a map so the road you care about runs across the page."),
             pcaw_P("Nothing about the counties has changed. Every county is the same distance from every ",
                    "other county as before. We have only changed our point of view."),
             pcaw_P("Each county's new position is its pair of <b>scores</b>: its <b>PC1 score</b> says how far ",
                    "along the main direction it sits, and its <b>PC2 score</b> says how far off that line it sits."),
             pcaw_box("notice", "What to notice",
                      pcaw_P("The cloud is now wide and flat. Most of the spread is left-to-right (PC1). The up-and-down ",
                             "spread (PC2) is small: ", pcaw_pct(res$ve2[2]), " of the total.")),
             pcaw_box("key", "Key idea",
                      pcaw_P("PCA is a rotation. It does not invent or remove anything. It lines the axes up with the ",
                             "data so that the first axis carries the most information."))
           )
         },
         
         s4 = {
           rot <- res$p2$x
           hi <- S$lab[which.max(rot[, 1])]; lo <- S$lab[which.min(rot[, 1])]
           off <- S$lab[which.max(abs(rot[, 2]))]
           tagList(
             pcaw_P("Since PC2 holds only ", pcaw_pct(res$ve2[2]), " of the differences, we can drop it. Each county ",
                    "slides straight down (or up) onto the PC1 line. The short orange lines show how far each one moves."),
             pcaw_P("Now each county is described by <b>one number instead of two</b>, and we have kept <b>",
                    pcaw_pct(res$ve2[1]), "</b> of the information. Reading left to right gives a single education ",
                    "ranking that blends both measures: <b>", hi, "</b> is highest and <b>", lo, "</b> is lowest."),
             pcaw_P("What did we give up? The up-and-down distances. The county that moved furthest was <b>", off,
                    "</b>, so it is the county this one-number summary describes least well."),
             pcaw_box("key", "Key idea",
                      pcaw_P("This is called <b>dimension reduction</b>: fewer numbers, most of the information. ",
                             "With ", k, " measures the idea is exactly the same, except we can't draw ", k,
                             " dimensions, so the math finds the directions for us. That's Part 3."))
           )
         },
         
         scree = {
           tagList(
             pcaw_P("Now we run the same procedure on all ", k, " measures. PCA finds PC1 (the direction of most ",
                    "spread), then PC2 (the most spread in what's left, at a right angle to PC1), then PC3, and so on, ",
                    "up to PC", k, ". All ", k, " components together hold 100% of the differences between counties, ",
                    "so nothing is lost until we decide to drop some."),
             pcaw_P("Each blue bar shows what one component adds. The orange line is the running total. ",
                    "Here PC1 explains <b>", pcaw_pct(ve[1]), "</b> and PC2 another <b>", pcaw_pct(ve[2]),
                    "</b>, so the first two together cover <b>", pcaw_pct(sum(ve[1:2])), "</b>. It takes <b>",
                    res$n_keep, "</b> components to pass the ", pcaw_pct(res$threshold), " line."),
             pcaw_P("This is called a <b>scree plot</b>. Scree is the loose rubble at the bottom of a cliff: ",
                    "the first few bars are the cliff, and the small flat bars at the end are rubble that mostly ",
                    "reflects noise."),
             pcaw_box("key", "How many to keep?",
                      pcaw_P("There is no single right answer. Common rules of thumb:"),
                      tags$ul(tags$li("keep enough to reach roughly 80% of the variation;"),
                              tags$li("stop where the bars flatten out (the \"elbow\");"),
                              tags$li("only keep components you can explain in plain words."))),
             pcaw_box("notice", "A caution",
                      pcaw_P("We have only ", n, " counties and ", k, " measures. With so few counties the later ",
                             "components are unstable, so we focus on the first two or three."))
           )
         },
         
         load = {
           t1 <- pcaw_top(res, 1); t2 <- pcaw_top(res, 2)
           side <- function(t, up, down) paste0(
             if (length(t$pos)) paste0("Counties with high ", pcaw_list(t$pos), " are pushed ", up, ". ") else "",
             if (length(t$neg)) paste0("Counties with high ", pcaw_list(t$neg), " are pulled ", down, ".") else "")
           tagList(
             pcaw_P("Each component is a <b>recipe</b>: a weighted mix of the ", k, " standardized measures. ",
                    "The weights are called <b>loadings</b>. The bars show the loadings for PC1 (blue) and PC2 (orange)."),
             pcaw_P("<b>How to read a bar.</b> A long bar means the measure is a major ingredient in that component. ",
                    "A short bar means it barely matters. A bar to the right means higher values of that measure push ",
                    "a county toward the positive side of the component. A bar to the left means they pull it toward ",
                    "the negative side."),
             pcaw_P("<b>PC1</b> (", pcaw_pct(ve[1]), " of the variation): ", side(t1, "to the right", "to the left"),
                    " That is why we describe PC1 as <b>", pc_names[1], "</b>."),
             pcaw_P("<b>PC2</b> (", pcaw_pct(ve[2]), "): ", side(t2, "up", "down"),
                    " That is why we describe PC2 as <b>", pc_names[2], "</b>."),
             pcaw_box("notice", "The sign is arbitrary",
                      pcaw_P("PCA could just as well have flipped every sign in a component; the story would be the ",
                             "same with left and right swapped. What matters is which measures sit on the same side and ",
                             "which sit on opposite sides. We flip each component so its biggest loading is positive.")),
             pcaw_box("key", "Key idea",
                      pcaw_P("Loadings answer the question <i>\"what does this component measure?\"</i> The name we give ",
                             "a component is our shorthand for its biggest loadings. PCA itself doesn't name anything."))
           )
         },
         
         heat = {
           np <- min(4, k)
           descr <- lapply(seq_len(np), function(j) {
             t <- pcaw_top(res, j)
             tags$li(HTML(paste0("<b>PC", j, "</b> (", pcaw_pct(ve[j]), "): ",
                                 if (length(t$pos)) paste0("higher with ", pcaw_list(t$pos)) else "",
                                 if (length(t$pos) && length(t$neg)) "; " else "",
                                 if (length(t$neg)) paste0("lower with ", pcaw_list(t$neg)) else "")))
           })
           tagList(
             pcaw_P("This grid shows the same loadings for the first ", np, " components at once. Rows are measures ",
                    "and columns are components. <b style='color:#1d63b3'>Blue</b> cells mean higher values push the ",
                    "score up. <b style='color:#c2521b'>Orange</b> cells mean they push it down. The stronger the ",
                    "colour, the bigger the weight."),
             pcaw_P("<b>Read down a column</b> to see what a component is made of. Look for the darkest cells:"),
             tags$ul(descr),
             pcaw_P("<b>Read across a row</b> to see where a measure \"lives\". A measure with one dark cell ",
                    "belongs mostly to that component. A measure spread across several columns is split between stories."),
             pcaw_box("notice", "What to notice",
                      pcaw_P("Each column's loadings, squared, add up to 1. So a component can't make everything ",
                             "important: if a few cells are dark, the rest must be pale. A column with just a few dark ",
                             "cells is a focused, easy-to-name component.")),
             pcaw_box("key", "Why later components are harder to name",
                      pcaw_P("PC3 and PC4 explain much less (", pcaw_pct(ve[3]), " and ", pcaw_pct(ve[min(4, k)]),
                             ") and often mix measures in ways that don't make a clean story. Treat their names as tentative."))
           )
         },
         
         score = {
           cty <- input$score_county; kk <- as.integer(input$score_pc)
           if (is.null(cty) || !cty %in% res$lab) cty <- S$lab[which.max(S$x)]
           if (is.null(kk) || is.na(kk)) kk <- 1
           cd <- pcaw_contrib(res, cty, kk)
           cd <- cd[order(abs(cd$contrib), decreasing = TRUE), ]
           tot <- sum(cd$contrib); a <- cd[1, ]
           small_w <- cd[which.max(abs(cd$z) * (abs(cd$w) < 0.2)), ]
           tagList(
             pcaw_P("Loadings become concrete when you watch one county's score being built. For each measure we ",
                    "multiply two things:"),
             tags$ol(tags$li(HTML("<b>how unusual the county is</b> on that measure (its standardized value), and")),
                     tags$li(HTML("<b>the measure's weight</b> in the component (its loading)."))),
             pcaw_P("Then we add up the results. The bars on the left do this one measure at a time, starting ",
                    "with the biggest push. The grey bar at the bottom is the total: the county's score."),
             pcaw_P("<b>", cty, "</b> has a PC", kk, " score of <b>", pcaw_snum(tot), "</b>. The biggest push comes ",
                    "from <b>", a$feature, "</b>: ", cty, " is at ", pcaw_val(a$value), " versus a ", st, " county ",
                    "average of ", pcaw_val(a$avg), ", which is ", pcaw_snum(a$z, 1), " typical gaps. ",
                    "Multiplied by its weight of ", pcaw_snum(a$w), ", that contributes <b>", pcaw_snum(a$contrib), "</b>."),
             pcaw_box("notice", "What to notice",
                      pcaw_P("A big push needs both: a county that is unusual on the measure <i>and</i> a measure with a ",
                             "big weight. ",
                             if (abs(small_w$z) > 1) paste0(cty, " is quite unusual on ", small_w$feature, " (",
                                                            pcaw_snum(small_w$z, 1), " typical gaps), but that measure's weight is only ",
                                                            pcaw_snum(small_w$w), ", so it barely moves the score.")
                             else "Being unusual on a low-weight measure barely moves the score.")),
             pcaw_box("try", "Try this",
                      pcaw_P("Switch to the county at the other end of PC1 (", S$lab[which.min(S$x)], ") and watch most bars flip direction. ",
                             "Then switch to PC2 and see how a different recipe ranks the same county differently."))
           )
         },
         
         map = {
           t1 <- pcaw_top(res, 1); t2 <- pcaw_top(res, 2)
           tagList(
             pcaw_P("Keep the first two components and every county becomes a point on a map. These two numbers ",
                    "hold <b>", pcaw_pct(sum(ve[1:2])), "</b> of the differences in all ", k, " measures."),
             pcaw_P("<b>Left to right (PC1, ", pc_names[1], ").</b> Counties further right tend to have higher ",
                    pcaw_list(t1$pos), if (length(t1$neg)) paste0(" and lower ", pcaw_list(t1$neg)) else "", ". ",
                    "<b>", S$lab[which.max(S$x)], "</b> is furthest right and <b>", S$lab[which.min(S$x)], "</b> furthest left."),
             pcaw_P("<b>Bottom to top (PC2, ", pc_names[2], ").</b> Counties higher up tend to have higher ",
                    pcaw_list(t2$pos), if (length(t2$neg)) paste0(" and lower ", pcaw_list(t2$neg)) else "", ". ",
                    "<b>", S$lab[which.max(S$y)], "</b> is at the top and <b>", S$lab[which.min(S$y)], "</b> at the bottom."),
             pcaw_P("Counties close together have similar profiles across all ", k, " measures. Counties far apart ",
                    "differ."),
             pcaw_box("notice", "Reading distances fairly",
                      pcaw_P("Both axes use the same scale, so distances are honest. The map is wider than it is tall ",
                             "because PC1 carries more of the differences than PC2.")),
             pcaw_box("key", "What the map leaves out",
                      pcaw_P("The other ", pcaw_pct(1 - sum(ve[1:2])), " of the variation lives in PC3 and beyond. Two ",
                             "counties can look close here and still differ on something those later components capture."))
           )
         },
         
         b1 = tagList(
           pcaw_P("A <b>biplot</b> lays two things on the same map: the <b>counties</b> (dots) and the ",
                  "<b>measures</b> (arrows). \"Bi\" means two."),
           pcaw_P("We start with the same county map as the last step: PC1 across, PC2 up. ",
                  "On its own, this map tells you <i>which</i> counties are similar. It doesn't tell you ",
                  "<i>why</i>. You'd have to remember what PC1 and PC2 mean."),
           pcaw_P("The arrows we add next answer the \"why\" directly on the picture, so you can read off what makes ",
                  "a county sit where it does without looking at the loadings chart."),
           pcaw_box("notice", "What to notice",
                    pcaw_P("The axes are fixed for the next three steps, so the counties stay put while we add layers."))
         ),
         
         b2 = {
           tg <- input$b2_var; if (is.null(tg) || !tg %in% res$vars) tg <- res$vars[1]
           pj <- pcaw_projection(res, tg)
           rho <- suppressWarnings(cor(pj$proj, pj$vals, method = "spearman"))
           hi <- which.max(pj$proj); lo <- which.min(pj$proj)
           q <- pj$ta$len^2
           tagList(
             pcaw_P("Here is one measure: <b>", nice[[tg]], "</b>. Its arrow points in the direction on the map ",
                    "where that measure <b>increases</b>. The dotted line extends it in both directions."),
             pcaw_P("<b>How to read it.</b> From a county, drop a straight line onto the dotted line so it meets ",
                    "at a right angle (dashed line, landing at the &times;). The further the &times; lands in the ",
                    "arrow's direction, the higher that county's value. The further it lands behind the start of ",
                    "the arrow, the lower."),
             pcaw_P("The two extremes check out: <b>", S$lab[hi], "</b> lands furthest along the arrow and has ",
                    pcaw_val(pj$vals[hi]), " (rank ", pj$rank[hi], " of ", n, "). <b>", S$lab[lo], "</b> lands ",
                    "furthest back and has ", pcaw_val(pj$vals[lo]), " (rank ", pj$rank[lo], " of ", n, ")."),
             pcaw_P("The table compares every county's position along the arrow with its real value. The ",
                    "ordering matches the real ranking with a correlation of <b>", pcaw_num(rho), "</b> ",
                    "(1 would be a perfect match)."),
             pcaw_box("notice", "How far to trust it",
                      pcaw_P("The map holds only ", pcaw_pct(sum(ve[1:2])), " of the variation. This map shows about <b>",
                             pcaw_pct(min(q, 1)), "</b> of ", nice[[tg]], "'s variation, and the arrow's length reflects that. ",
                             "Longer arrows give more reliable readings.")),
             pcaw_box("try", "Try this",
                      pcaw_P("Pick a measure with a short arrow and see how much worse the ordering gets. Tick ",
                             "<i>Show every county's position</i> to see all the drop-lines at once."))
           )
         },
         
         b3 = {
           af <- pcaw_angle_facts(res)
           A <- res$A; q <- A$len^2
           best <- which.max(q); worst <- which.min(q)
           tagList(
             pcaw_P("Now all ", k, " arrows are on the map. Each one reads exactly like the single arrow in the ",
                    "last step, and together they show how the measures relate to each other."),
             pcaw_P("<b>Direction</b>: where on the map that measure is high. <b>Length</b>: how well the map shows ",
                    "that measure. The dashed circle marks a perfect fit. <b>", A$lab[best], "</b> comes closest (",
                    pcaw_pct(q[best]), " of its variation shown). <b>", A$lab[worst], "</b> has the shortest arrow (",
                    pcaw_pct(q[worst]), "), so treat readings for it with care."),
             pcaw_P("<b>Angles between arrows</b> show how measures move together:"),
             tags$ul(
               tags$li(HTML(paste0("<b>Small angle</b>: they rise together. ", af$same$a, " and ", af$same$b,
                                   " are only about ", max(1, round(af$same$deg)), "&deg; apart; their actual correlation across counties is ",
                                   pcaw_num(af$same$r), "."))),
               tags$li(HTML(paste0("<b>Opposite directions</b>: when one is high the other tends to be low. ",
                                   af$opp$a, " and ", af$opp$b, " are ", round(af$opp$deg),
                                   "&deg; apart; correlation ", pcaw_num(af$opp$r), "."))),
               tags$li(HTML(paste0("<b>Right angle</b>: little relationship. ", af$right$a, " and ", af$right$b,
                                   " are ", round(af$right$deg), "&deg; apart; correlation ", pcaw_num(af$right$r), ".")))),
             pcaw_box("key", "Putting it together",
                      pcaw_P("Groups of arrows pointing the same way are the underlying \"stories\" from the loadings step. ",
                             "A county that sits far out in the direction of a group is high on those measures. A county ",
                             "near the centre is close to average on most of them.")),
             pcaw_box("try", "Try this",
                      pcaw_P("Use <i>Highlight one measure</i> to pick out an arrow, then find the counties that sit ",
                             "furthest along it. Check them against step 13."))
           )
         },
         
         recap = {
           tagList(
             h4("Cheat sheet"),
             tags$ul(
               tags$li(HTML("<b>Standardize</b>: put each measure on the same ruler (typical gaps from the average county) so each gets an equal vote.")),
               tags$li(HTML("<b>Principal component</b>: a new direction through the data, chosen to line up with the biggest differences between counties. Each one is at a right angle to the ones before it.")),
               tags$li(HTML("<b>Share of variation</b>: how much of the differences between counties a component captures. The scree plot shows these.")),
               tags$li(HTML("<b>Loading</b>: a measure's weight in a component's recipe. Big = important ingredient. The sign says which way it pushes.")),
               tags$li(HTML("<b>Score</b>: a county's position on a component. It is the sum of (how unusual the county is on each measure) &times; (that measure's loading).")),
               tags$li(HTML("<b>Biplot</b>: counties as dots, measures as arrows. Arrows point toward higher values. Small angles mean measures move together. Longer arrows are shown more faithfully."))
             ),
             h4("Cautions"),
             tags$ul(
               tags$li(HTML("<b>PCA describes, it doesn't explain.</b> It shows which measures move together, not why, and not what causes what.")),
               tags$li(HTML("<b>Signs are arbitrary.</b> A component could be flipped without changing its meaning; only which measures share a side matters.")),
               tags$li(HTML(paste0("<b>The two-number map is a summary.</b> It holds ", pcaw_pct(sum(ve[1:2])),
                                   " of the variation here; the rest is in later components."))),
               tags$li(HTML("<b>The result depends on which measures go in.</b> Measures that overlap (such as two uninsured rates, or the three education measures) add extra weight to their shared story.")),
               tags$li(HTML(paste0("<b>Everything is relative to ", st, ".</b> \"High\" means high among ", st,
                                   " counties, not nationally."))),
               tags$li(HTML(paste0("<b>Small numbers.</b> With ", n, " counties, treat the patterns as suggestive and check that they hold in other years or states.")))
             ),
             pcaw_box("notice", "How this connects to the Human capital score",
                      pcaw_P("The Human capital score in this app is the PC1 score from this kind of analysis, rescaled ",
                             "to run from 0 to 100 within each state. One difference: before scoring, the app flips the dropout ",
                             "and both uninsured rates (multiplies them by &minus;1), so that a higher score always means more ",
                             "capital. That reverses those arrows but doesn't change the overall pattern. The ",
                             "<b>Capital Deep Dive</b> tab shows the same kind of biplot for every capital and every state.")),
             pcaw_box("key", "In one sentence",
                      pcaw_P("PCA turns many related measures into a few summary scores, ordered from most to least ",
                             "informative, so that counties can be compared and mapped on what matters most."))
           )
         },
         
         NULL)
}

# ==============================================================================
# Server
# ==============================================================================
pcaWalkthroughServer <- function(id, data, state = "Vermont",
                                 vars = pcaw_default_vars,
                                 var_labels = pcaw_default_labels,
                                 two_vars = c("bach_plus", "hs_or_higher"),
                                 target = "bach_plus",
                                 threshold = 0.80,
                                 pc_names = c("education and work", "health insurance")) {
  moduleServer(id, function(input, output, session) {
    get_data <- if (is.reactive(data)) data else function() data
    
    res <- reactive({
      pcaw_compute(get_data(), state = state, vars = vars, var_labels = var_labels,
                   two_vars = two_vars, threshold = threshold)
    })
    
    # Fill in the selectors once the data is ready
    observeEvent(res(), {
      r <- res()
      updateSelectInput(session, "score_county", choices = sort(r$lab),
                        selected = r$S$lab[which.max(r$S$x)])
      ch <- setNames(r$vars, r$nice)
      updateSelectInput(session, "b2_var", choices = ch,
                        selected = if (target %in% r$vars) target else r$vars[1])
      updateSelectInput(session, "b3_hl", choices = c("None" = "None", ch), selected = "None")
      np <- min(3, length(r$vars))
      updateRadioButtons(session, "score_pc", choices = setNames(seq_len(np), paste0("PC", seq_len(np))),
                         selected = 1, inline = TRUE)
    })
    
    # ---- Plots ----
    output$plot_std   <- renderPlot(pcaw_plot_standardize(res()), res = 96)
    output$plot_s1    <- renderPlot(pcaw_plot_s1(res()), res = 96)
    output$plot_s2    <- renderPlot(pcaw_plot_s2(res()), res = 96)
    output$plot_s3    <- renderPlot(pcaw_plot_s3(res()), res = 96)
    output$plot_s4    <- renderPlot(pcaw_plot_s4(res()), res = 96)
    output$plot_scree <- renderPlot(pcaw_plot_scree(res()), res = 96)
    output$plot_load  <- renderPlot(pcaw_plot_loadings(res(), pc_names), res = 96)
    output$plot_heat  <- renderPlot(pcaw_plot_heatmap(res()), res = 96)
    output$plot_score <- renderPlot({
      req(input$score_county, input$score_pc)
      pcaw_plot_score(res(), input$score_county, as.integer(input$score_pc))
    }, res = 96)
    output$plot_map   <- renderPlot(pcaw_plot_map(res()), res = 96)
    output$plot_b1    <- renderPlot(pcaw_plot_b1(res()), res = 96)
    output$plot_b2    <- renderPlot({
      req(input$b2_var)
      pcaw_plot_b2(res(), input$b2_var, isTRUE(input$b2_all))
    }, res = 96)
    output$plot_b3    <- renderPlot({
      pcaw_plot_b3(res(), isTRUE(input$b3_circle), if (is.null(input$b3_hl)) "None" else input$b3_hl)
    }, res = 96)
    
    # ---- Text ----
    lapply(pcaw_steps, function(s) {
      output[[paste0("txt_", s)]] <- renderUI(pcaw_text(s, res(), input, pc_names))
    })
    
    # ---- Tables ----
    output$tbl_intro <- renderTable({
      r <- res()
      tb <- data.frame(County = r$lab, lapply(r$pct, function(v) sprintf("%.1f", v)),
                       check.names = FALSE)
      names(tb)[-1] <- r$nice
      tb[order(tb$County), ]
    }, striped = TRUE, spacing = "s", align = "l")
    
    output$tbl_score <- renderTable({
      req(input$score_county, input$score_pc)
      r <- res()
      cd <- pcaw_contrib(r, input$score_county, as.integer(input$score_pc))
      cd <- cd[order(abs(cd$contrib), decreasing = TRUE), ]
      data.frame(Measure = cd$feature,
                 County = pcaw_val(cd$value),
                 `County average` = pcaw_val(cd$avg),
                 `How unusual (typical gaps)` = pcaw_snum(cd$z, 1),
                 `Weight (loading)` = pcaw_snum(cd$w),
                 `Contribution` = pcaw_snum(cd$contrib),
                 check.names = FALSE)
    }, striped = TRUE, spacing = "s")
    
    output$tbl_b2 <- renderTable({
      req(input$b2_var)
      r <- res(); pj <- pcaw_projection(r, input$b2_var)
      o <- order(pj$proj, decreasing = TRUE)
      data.frame(`Order along arrow` = seq_along(o), County = r$lab[o],
                 `Actual value` = pcaw_val(pj$vals[o]), `Actual rank` = pj$rank[o],
                 check.names = FALSE)
    }, striped = TRUE, spacing = "xs")
    
    output$dl_loadings <- downloadHandler(
      filename = function() paste0("pca_loadings_", gsub(" ", "_", state), ".csv"),
      content = function(file) {
        r <- res()
        out <- data.frame(variable = r$nice[rownames(r$pca$rotation)],
                          round(r$pca$rotation, 3), check.names = FALSE)
        write.csv(out, file, row.names = FALSE)
      }
    )
    
    # ---- Back / Next ----
    cur <- reactive({ s <- input$steps; if (is.null(s)) pcaw_steps[1] else s })
    output$progress <- renderText(sprintf("Step %d of %d", match(cur(), pcaw_steps), length(pcaw_steps)))
    go <- function(delta) {
      i <- match(cur(), pcaw_steps) + delta
      i <- max(1, min(length(pcaw_steps), i))
      updateNavlistPanel(session, "steps", selected = pcaw_steps[i])
    }
    observeEvent(input$prev, go(-1))
    observeEvent(input$nxt,  go(1))
  })
}

# ======================== end of PCA walkthrough ==============================

# Setup: capitals, variables (the same for every state)

capital_info <- data.frame(
  capital = c("Financial",
              "Built",
              "Political",
              "Social",
              "Natural",
              "Human",
              "Cultural"),
  method = rep("PCA", 7),
  description = c(
    "Money and financial resources available in the community for investment, savings, and local government.",
    "Physical infrastructure like housing, public services, broadband, hospitals, and businesses.",
    "Ability of a community to access power, influence decisions, and participate in civic life.",
    "Networks, trust, and connections between people and organizations in the community.",
    "Environmental resources and amenities such as land, water, farmland, and conservation areas.",
    "Skills, education, and health of the people living in the community.",
    "Traditions, arts, heritage, and the ways people understand the world."
  ),
  stringsAsFactors = FALSE
)

# scoring notes for each capital (shown on the Methodology tab)
capital_info$notes <- c(
  "First principal component (following Schmit et al.). Variables are per household and log-transformed where skewed; poverty and SNAP are reverse-coded so a higher score means more capital.",
  "First principal component. Variables are per household and log-transformed where skewed; no internet, highway proximity, and no vehicle are reverse-coded.",
  "First principal component. Turnout is adjusted for small counties (see data warnings); contribution variables are per household and log-transformed.",
  "First principal component of all Social variables in the variable list. Nonprofits per 1,000 people is log(1 + x) transformed.",
  "First principal component of all Natural variables in the variable list (land, water, and soil). Air quality is left out because EPA monitors cover only about 30% of counties, mostly larger ones. Missing values (mainly soil-survey gaps) are filled with the state median. Farmland share is capped at 100%; crop sales per acre is log(1 + x) transformed; soil erodibility is reverse-coded.",
  "First principal component of all Human variables in the variable list. Dropout and uninsured rates (both versions) are reverse-coded so a higher score means more capital.",
  "First principal component of all Cultural variables in the variable list. Museums and performing arts per 10,000 people are log(1 + x) transformed."
)

var_info <- data.frame(
  capital = c(rep("Financial", 4),
              rep("Built", 9),
              rep("Political", 3)),
  variable = c(
    # Financial
    "Median Household Income (log)",
    "People in Poverty per Household (log)",
    "SNAP Recipients per Household (log)",
    "Bank Deposits per Household (log)",
    
    # Built
    "% Population Within 1 Mile of a Public School",
    "% Population Within 1 Mile of a Park",
    "% Households With a Smartphone",
    "% Households With No Internet Access",
    "% Open Space",
    "% Population Within 150 m of a Highway",
    "Hospitals per Household (log)",
    "Public Transit Stops per Household (log)",
    "Workers With No Vehicle per Household (log)",
    
    # Political
    "Voter Turnout (%)",
    "Political Contributions per Household (log)",
    "Average Political Contribution ($, log)"
  ),
  source = c(
    # Financial 
    "2024 Census ACS 5-Year Estimates (ACSST5Y2024)",
    "Small Area Income and Poverty Estimates (SAIPE)",
    "County SNAP participation 2024; Census ACS households",
    "County Bank Deposits for the year ending 6/30/2025 (FDIC Summary of Deposits); Census ACS households",
    
    # Built 
    "2020 Percent of Children Aged 5-17 Living Within 1 Mile of a Public School (CDC)",
    "2020 Percent of People Living Within 1 Mile of a Park (CDC)",
    "2022 Number of Households With a Smartphone (CDC)",
    "2022 Number of Households With No Internet Access (CDC)",
    "2021 Percent of Land Used for Development - Open Space (CDC)",
    "2020 Percent of Population Living Within 150 meters of a Highway (CDC)",
    "2020 Number of Hospitals (CDC); Census ACS Households",
    "BTS National Transit Map stops (NTAD) 2024; Census ACS Households",
    "Census ACS 2024 (B08014); Census ACS Households",
    
    # Political 
    "2024 Presidential Election Returns (MIT Election Lab); Census ACS 2024 CVAP (B29001); adjusted, see data warnings",
    "2024 FEC Campaign Finance Data; Census ACS Households",
    "2024 FEC Campaign Finance Data; Census ACS Households"
  ),
  stringsAsFactors = FALSE
)

# Definitions for Financial, Built, and Political variables (the other four capitals are defined in cc_var_info below)
var_info$definition <- ""
var_info$definition[match(c(
  "Median Household Income (log)",
  "People in Poverty per Household (log)",
  "SNAP Recipients per Household (log)",
  "Bank Deposits per Household (log)",
  "% Population Within 1 Mile of a Public School",
  "% Population Within 1 Mile of a Park",
  "% Households With a Smartphone",
  "% Households With No Internet Access",
  "% Open Space",
  "% Population Within 150 m of a Highway",
  "Hospitals per Household (log)",
  "Public Transit Stops per Household (log)",
  "Workers With No Vehicle per Household (log)",
  "Voter Turnout (%)",
  "Political Contributions per Household (log)",
  "Average Political Contribution ($, log)"
), var_info$variable)] <- c(
  "log(median household income)",
  "log(people below poverty / households); reverse-coded",
  "log(SNAP recipients / households); reverse-coded",
  "log(bank deposits in dollars / households)",
  "Share of the population within 1 mile of a public school",
  "Share of the population within 1 mile of a park",
  "Households with a smartphone / households (estimated where the survey count exceeded households)",
  "Households with no internet access / households; reverse-coded",
  "Share of county area that is open space (estimated for Alaska, Hawaii, and Oglala Lakota)",
  "Share of the population within 150 m of a highway; reverse-coded",
  "log(hospitals / households)",
  "log(bus + subway + tram/light rail + rail stops / households)",
  "log(workers in households with no vehicle / households); reverse-coded",
  "Presidential votes / citizen voting-age population. Adjusted: eligible-voter counts inflated by prisons/bases/colleges are recomputed from households, and small counties are smoothed toward the state average. Capped at 100.",
  "log(number of contributions / households)",
  "log(1 + average dollars per contribution)"
)

# Social, Natural, Human, and Cultural variables: generated from variable_list.xlsx.
# Every row the workbook assigns to one of these capitals is a PCA variable for that capital.
#   variable = name shown in the app    col = column in the merged CSV    short = biplot arrow label
#   transform "log1p" = log(1 + x);  cap100 = cap at 100;  reverse = lower is better (flipped before PCA);
#   count = blank means 0 (no monitor / no reported days) instead of the state median
# A row whose column is not in the merged CSV is skipped automatically (with a console message).
v <- function(capital, variable, col, short, source, definition,
              transform = "none", cap100 = FALSE, reverse = FALSE, count = FALSE) {
  data.frame(capital = capital, variable = variable, col = col, short = short, source = source,
             definition = definition, transform = transform, cap100 = cap100, reverse = reverse,
             count = count, stringsAsFactors = FALSE)
}
cc_var_info <- do.call(rbind, list(
  v("Social", "Homeownership rate", "homeown", "Homeownership",
    "Census ACS 2024",
    "Owner-occupied / all occupied housing units"),
  v("Social", "Share born in state of residence", "native_state", "Born in state",
    "Census ACS 2024",
    "Residents born in their current state / total population"),
  v("Social", "Share of households in home since before 2000", "longterm_res", "Long-term residents",
    "Census ACS 2024",
    "Households that moved in before 2000 / all households"),
  v("Social", "Share family households", "family_hh", "Family households",
    "Census ACS 2024",
    "Family households / all households"),
  v("Social", "Membership associations per 1,000 people", "associations_per1k", "Associations",
    "Census County Business Patterns 2023",
    "Establishments in NAICS 813110, 813410, 813910, 813920, 813930, 713910, 713940, 713950, 711211 / population x 1,000"),
  v("Social", "Nonprofits per 1,000 people", "nonprofits_per1k", "Nonprofits",
    "IRS Exempt Organizations Business Master File; Census ZCTA-county file 2020",
    "IRS-registered nonprofits (assigned to counties by ZIP code) / population x 1,000; log(1 + x) applied in the app", transform = "log1p"),
  v("Social", "Average household size", "hh_size", "Household size",
    "Census ACS",
    "Household population / occupied households (published to 2 decimals)"),
  v("Natural", "Share of area that is water", "water_share", "Water area",
    "Census county area 2024",
    "Water area / (land + water area)"),
  v("Natural", "Farmland as share of land area", "farm_land_share", "Farmland",
    "USDA NASS Census of Agriculture 2022; Census county area 2024",
    "Farm acres / county land acres; capped at 100% in the app", cap100 = TRUE),
  v("Natural", "Crop sales per farm acre", "crop_sales_per_acre", "Crop sales",
    "USDA NASS Census of Agriculture 2022",
    "Crop sales / farm acres; log(1 + x) applied in the app", transform = "log1p"),
  v("Natural", "Soil organic carbon, top 30 cm (kg/m2)", "soil_soc_0_30_kgm2", "SOC 0-30 cm",
    "USDA NRCS SSURGO (Soil Data Access)",
    "Soil organic carbon in the top 30 cm, area-weighted over all mapped soils in the county"),
  v("Natural", "Share of soils that are prime farmland", "soil_prime_share", "Prime soils",
    "USDA NRCS SSURGO (Soil Data Access)",
    "Acres of map units where all areas are prime farmland / surveyed acres"),
  v("Natural", "Soil organic carbon, top 100 cm (kg/m2)", "soil_soc_0_100_kgm2", "SOC 0-100 cm",
    "USDA NRCS SSURGO (Soil Data Access)",
    "Soil organic carbon in the top 100 cm, area-weighted over mapped soils (same method as the 0\u201330 cm field)"),
  v("Natural", "Soil erodibility (K factor, whole soil)", "soil_kw_surface", "Erodibility",
    "USDA NRCS SSURGO (Soil Data Access)",
    "Area-weighted surface-layer Kw (whole-soil K factor); reverse-coded", reverse = TRUE),
  v("Natural", "Soil loss tolerance (T factor)", "soil_t_factor", "Soil T factor",
    "USDA NRCS SSURGO (Soil Data Access)",
    "Area-weighted T factor (1\u20135)"),
  v("Natural", "Share of soils that are prime farmland (including conditional)", "soil_prime_cond_share", "Prime (incl. cond.)",
    "USDA NRCS SSURGO (Soil Data Access)",
    "Acres of all prime farmland classes, including 'prime if\u2026' classes / surveyed acres"),
  v("Natural", "Share of soils that are farmland of statewide importance", "soil_statewide_share", "Statewide import.",
    "USDA NRCS SSURGO (Soil Data Access)",
    "Acres classed as farmland of statewide importance / surveyed acres; each state sets its own criteria, so compare across states with caution"),
  v("Natural", "Share of soils in land capability class I\u2013II", "soil_capI_II_share", "Capability I-II",
    "USDA NRCS SSURGO (Soil Data Access)",
    "Acres in land capability class I or II / surveyed acres (irrigated vs non-irrigated class not documented)"),
  v("Human", "Share with bachelor's degree or higher", "bach_plus", "Bachelor's+",
    "Census ACS 2024",
    "Adults 25+ with a bachelor's or higher / adults 25+"),
  v("Human", "Share with high school diploma or higher", "hs_or_higher", "HS or higher",
    "Census ACS 2024",
    "Adults 25+ with a high school diploma or higher / adults 25+"),
  v("Human", "Labor force participation rate", "lfp", "Labor force part.",
    "Census ACS 2024",
    "In labor force / population 16+"),
  v("Human", "Share of civilian labor force employed", "employed", "Employed",
    "Census ACS 2024",
    "Employed / civilian labor force"),
  v("Human", "Share of population aged 18-64", "pop_18_64", "Age 18-64",
    "Census ACS 2024",
    "Population aged 18-64 / total population"),
  v("Human", "Share of 16-19 year olds who dropped out", "dropout_16_19", "Dropout 16-19",
    "Census ACS 2024",
    "Teens 16-19 not enrolled and without a diploma / teens 16-19; reverse-coded", reverse = TRUE),
  v("Human", "Share uninsured", "uninsured", "Uninsured",
    "Census ACS 2024",
    "People without health insurance / civilian noninstitutionalized population; reverse-coded", reverse = TRUE),
  v("Human", "Share with high school diploma only", "hs_only", "HS only",
    "Census ACS",
    "Adults 25+ whose highest level is a high school diploma/GED / adults 25+"),
  v("Human", "Share uninsured, ages 18-64", "uninsured_18_64", "Uninsured 18-64",
    "Census ACS",
    "People 18\u201364 without health insurance / civilian noninstitutionalized population 18\u201364; reverse-coded", reverse = TRUE),
  v("Cultural", "Racial/ethnic fractionalization", "ethnic_frac", "Fractionalization",
    "Census ACS 2024",
    "1 - sum of squared shares across 8 race/ethnicity groups"),
  v("Cultural", "Share international", "foreign_born", "International",
    "Census ACS 2024",
    "International residents / total population"),
  v("Cultural", "Share of workers in arts, design, entertainment & media", "arts_workers", "Arts workers",
    "Census ACS 2024",
    "Arts, design, entertainment, sports & media workers / employed civilians 16+"),
  v("Cultural", "Share of workers in management, business, science & arts", "creative_occ", "Mgmt/sci/arts workers",
    "Census ACS 2024",
    "Management, business, science & arts workers / employed civilians 16+"),
  v("Cultural", "Museums & historical sites per 10,000 people", "museums_per10k", "Museums",
    "Census County Business Patterns 2023",
    "Establishments in NAICS 712110 (museums) + 712120 (historical sites) / population x 10,000; log(1 + x) applied in the app", transform = "log1p"),
  v("Cultural", "Performing arts companies & independent artists per 10,000 people", "perf_arts_per10k", "Performing arts",
    "Census County Business Patterns 2023",
    "Establishments in NAICS 711110, 711130 (theater, music groups) + 711510 (independent artists) / population x 10,000; log(1 + x) applied in the app", transform = "log1p"),
  v("Cultural", "Share minority", "minority_share", "Minority share",
    "Census ACS",
    "1 - (non-Hispanic white / total population)"),
  v("Cultural", "Share with limited English", "limited_english", "Limited English",
    "Census ACS",
    "Limited-English Households / Total # of Households")
))
var_info <- rbind(var_info, cc_var_info[, names(var_info)])


# Data files

# The app looks for each CSV in these places, in order. Add your own folder if needed.
find_file <- function(name) {
  Filter(file.exists, c(name,                                  # working directory / app folder
                        file.path("~/Desktop/STAT 711", name),
                        file.path("~/Desktop", name),
                        file.path("~/Downloads", name)))[1]
}

# One merged CSV with every county and all seven capitals' variables
# (big2_fixed.csv joined to county_capitals_2024.csv on County; one row per county)
data_file <- find_file("big2_county_capitals_merged.csv")
if (is.na(data_file)) {
  stop("Can't find big2_county_capitals_merged.csv. Working directory is: ", getwd(),
       "\nPut the CSV there, or add its folder to find_file().")
}

# quote = "\"" matters: names like O'Brien and Prince George's contain apostrophes,
# which read.csv would otherwise treat as the start of a quoted string.
read_big <- function(f) {
  read.csv(f, check.names = FALSE, stringsAsFactors = FALSE,
           quote = "\"", encoding = "UTF-8", na.strings = c("NA", "", "-"),
           colClasses = c(fips = "character", GEOID = "character"))   # keep leading zeros
}
big <- read_big(data_file)

# App variable name -> column name in the merged CSV (Financial, Built, Political)
col_map <- c(
  # Financial
  "Median Household Income (log)"                     = "log_median_hh_income",
  "People in Poverty per Household (log)"             = "log_in_poverty_per_hh",
  "SNAP Recipients per Household (log)"               = "log_snappop_per_hh",
  "Bank Deposits per Household (log)"                 = "log_deposits_per_hh",
  # Built
  "% Population Within 1 Mile of a Public School"     = "pct_1_mi_to_public_school",
  "% Population Within 1 Mile of a Park"              = "pct_1_mi_to_park",
  "% Households With a Smartphone"                    = "pct_hh_with_smartphone",
  "% Households With No Internet Access"              = "pct_hh_no_internet_access",
  "% Open Space"                                      = "pct_open_space",
  "% Population Within 150 m of a Highway"            = "pct_within_150m_of_a_hw",
  "Hospitals per Household (log)"                     = "log_hospitals_per_hh",
  "Public Transit Stops per Household (log)"          = "log_transit_per_hh",
  "Workers With No Vehicle per Household (log)"       = "log_no_vehicle_per_hh",
  # Political
  "Voter Turnout (%)"                                 = "voter_turnout_pct",
  "Political Contributions per Household (log)"       = "log_contribs_per_hh",
  "Average Political Contribution ($, log)"           = "log_avg_contrib"
)

# Variables where a HIGHER value means LESS capital. They are flipped (multiplied by -1)
# before the PCA so that a higher capital score always means more capital.
reverse_vars <- c("People in Poverty per Household (log)",
                  "SNAP Recipients per Household (log)",
                  "% Households With No Internet Access",
                  "% Population Within 150 m of a Highway",
                  "Workers With No Vehicle per Household (log)")
# plus every lower-is-better variable in the Social/Natural/Human/Cultural list
reverse_vars <- c(reverse_vars, cc_var_info$variable[cc_var_info$reverse])

# Short names for the biplot arrows (reversed variables get a note). Other variables are shortened automatically.
short_names <- c(
  "Median Household Income (log)"                 = "Income",
  "People in Poverty per Household (log)"         = "Poverty",
  "SNAP Recipients per Household (log)"           = "SNAP",
  "Bank Deposits per Household (log)"             = "Bank deposits",
  "% Population Within 1 Mile of a Public School" = "School within 1 mi",
  "% Population Within 1 Mile of a Park"          = "Park within 1 mi",
  "% Households With a Smartphone"                = "Smartphone",
  "% Households With No Internet Access"          = "No internet",
  "% Open Space"                                  = "Open space",
  "% Population Within 150 m of a Highway"        = "Near highway",
  "Hospitals per Household (log)"                 = "Hospitals",
  "Public Transit Stops per Household (log)"      = "Transit stops",
  "Workers With No Vehicle per Household (log)"   = "No vehicle",
  "Voter Turnout (%)"                             = "Voter turnout",
  "Political Contributions per Household (log)"   = "Contributions",
  "Average Political Contribution ($, log)"       = "Avg. contribution"
)
short_names <- c(short_names, setNames(cc_var_info$short, cc_var_info$variable))
short_label <- function(v) {
  s <- ifelse(v %in% names(short_names), unname(short_names[v]), strtrim(v, 26))
  ifelse(v %in% reverse_vars, paste0(s, " (reversed)"), s)
}

# Social, Natural, Human, and Cultural capitals come from the capitals half of the same merged CSV.
# NOTE: those share columns were rescaled to 0-100 (percent) before the merge, to match big2.

# App variable name -> column name in the merged CSV (Social, Natural, Human, Cultural)
# Skip any listed variable whose column is not in the merged CSV (it can be added to the CSV later)
absent <- setdiff(cc_var_info$col, names(big))
if (length(absent) > 0) {
  message("Skipping variables not in the data file: ", paste(absent, collapse = ", "))
  var_info    <- var_info[!var_info$variable %in% cc_var_info$variable[cc_var_info$col %in% absent], , drop = FALSE]
  cc_var_info <- cc_var_info[!cc_var_info$col %in% absent, , drop = FALSE]
}
cc_col_map <- lapply(split(cc_var_info, factor(cc_var_info$capital, levels = c("Social", "Natural", "Human", "Cultural"))),
                     function(d) setNames(d$col, d$variable))

cc_map_flat  <- setNames(unlist(cc_col_map, use.names = FALSE),
                         unlist(lapply(cc_col_map, names), use.names = FALSE))

# Value fixes set in cc_var_info: cap at 100, then log(1 + x). Variables not listed there are unchanged.
apply_tr <- function(x, v) {
  i <- match(v, cc_var_info$variable)
  if (is.na(i)) return(x)
  if (cc_var_info$cap100[i]) x <- pmin(x, 100)
  if (cc_var_info$transform[i] == "log1p") x <- log1p(x)
  x
}

real_vars_big <- names(col_map)
real_vars_cc  <- unlist(lapply(cc_col_map, names), use.names = FALSE)
real_vars     <- c(real_vars_big, real_vars_cc)

# The merged CSV has County as "Autauga County, Alabama": the state is the part after the comma
big$State <- sub("^.*, ", "", big$County)

# every variable in var_info needs a column mapping
stopifnot(setequal(names(col_map), var_info$variable[var_info$capital %in% c("Financial", "Built", "Political")]),
          setequal(real_vars_cc,  var_info$variable[!var_info$capital %in% c("Financial", "Built", "Political")]),
          all(c("County", "State", col_map, cc_map_flat, "num_households", "median_hh_income",
                "low_reliability", "data_quality_note") %in% names(big)))

for (col in col_map) big[[col]] <- suppressWarnings(as.numeric(big[[col]]))

# Count variables where a blank means "none" (no monitor, no reported days) are filled with 0.
# Every other blank is filled with the state median below.
count_vars <- cc_var_info$variable[cc_var_info$count]

# Turnout in the merged CSV is already adjusted for small counties and capped at 100 (percent, not a fraction)

# Capitals-file columns to numeric (they are already on the same 0-100 scale as big2's pct_ columns)
for (col in cc_map_flat) big[[col]] <- suppressWarnings(as.numeric(big[[col]]))

# Matching counties to the map
# County names are only unique within a state (there are 30+ "Washington" counties),
# so everything is matched on state AND county. Names are normalized first so that
# "St. Clair" = "St Clair", "DeKalb" = "De Kalb", "O'Brien" = "Obrien", and so on.
norm_name <- function(x) {
  x <- tolower(x)
  x <- iconv(x, "UTF-8", "ASCII", sub = "?")   # the CSV has a broken n-tilde in Dona Ana
  x <- gsub("\\?+", "n", x)
  x <- sub(",.*$", "", x)                      # "Dona Ana, New Mexico" -> "Dona Ana"
  x <- sub(" (county|parish|municipio|planning region|borough|census area)$", "", x)
  gsub("[^a-z]", "", x)
}

# Name shown in the app (CSV spelling, without the ", State" suffix)
clean_county <- function(x) {
  x <- sub(",.*$", "", x)
  sub("^Do[^a-zA-Z ]+a Ana", "Do\u00f1a Ana", x)
}

# Full "County, State" label with the Dona Ana spelling fixed (used by the Compare tab)
fix_label <- function(x) sub("Do[^a-zA-Z ]+a Ana", "Do\u00f1a Ana", x)

big$state_key  <- tolower(trimws(big$State))
big$county_key <- norm_name(big$County)

# Virginia independent cities that the maps package draws as their own polygons.
# The CSV calls them "Norfolk city", etc.
va_city_polys <- c("suffolk", "hampton", "newport news", "norfolk", "virginia beach")

# Setup: state and county geometry

# Connecticut: the maps package only has the old counties, but the data uses the 9 planning
# regions (2022+). ct_planning_regions.csv holds their outlines (columns region, poly, x, y);
# it is turned into a "map" object so it plugs into the same code as every other state.
ct_file <- find_file("ct_planning_regions.csv")
ct_map <- NULL
if (!is.na(ct_file)) {
  v <- read.csv(ct_file, stringsAsFactors = FALSE)
  pieces <- split(v, factor(v$poly, levels = unique(v$poly)))
  xs <- unlist(lapply(pieces, function(p) c(p$x, NA)))
  ys <- unlist(lapply(pieces, function(p) c(p$y, NA)))
  ct_map <- list(x = head(xs, -1), y = head(ys, -1),
                 range = c(range(xs, na.rm = TRUE), range(ys, na.rm = TRUE)),
                 names = paste0("connecticut,", tolower(vapply(pieces, function(p) p$region[1], ""))))
  class(ct_map) <- "map"
}

# All county polygons in the maps package. Names look like "vermont,addison",
# and multi-part counties (islands, etc.) have suffixes like "florida,okaloosa:main".
all_county_names <- map("county", plot = FALSE, fill = TRUE)$names

# Lowercase state keys. DC is not a state, and Alaska and Hawaii are not
# in this database, so they are not offered.
state_keys <- setdiff(unique(sub(",.*$", "", all_county_names)), "district of columbia")

# Build one state: county map, data, county info
build_state <- function(key) {
  if (key == "connecticut" && !is.null(ct_map)) {
    m <- ct_map                                  # planning regions instead of the old counties
  } else {
    region_names <- unique(all_county_names[startsWith(all_county_names, paste0(key, ","))])
    m <- map("county", regions = region_names, exact = TRUE, plot = FALSE, fill = TRUE)
  }
  raw <- sub("^[^,]*,", "", sub(":.*$", "", m$names))
  
  # Match each polygon to this state's rows in the big CSV (state first, then county)
  rows     <- big[big$state_key == key, , drop = FALSE]
  poly_key <- norm_name(ifelse(key == "virginia" & raw %in% va_city_polys,
                               paste(raw, "city"), raw))
  hit <- match(poly_key, rows$county_key)      # NA = polygon with no data row
  
  # Polygons with data get the CSV name; polygons without get the map's name
  m$county <- ifelse(is.na(hit), tools::toTitleCase(raw), clean_county(rows$County[hit]))
  m$label  <- ifelse(is.na(hit), NA_character_, fix_label(rows$County[hit]))   # full "County, State" (Compare tab)
  
  # One row per county that has data
  has    <- !is.na(hit)
  keep   <- !duplicated(poly_key[has])
  r_use  <- rows[hit[has][keep], , drop = FALSE]
  cty    <- clean_county(r_use$County)
  o      <- order(cty)
  cty    <- cty[o]
  r_use  <- r_use[o, , drop = FALSE]
  
  # Real data for these counties (all seven capitals come from the same merged table)
  srcs <- list(big = list(rows = r_use, map = c(col_map, cc_map_flat), counts = count_vars))
  
  # One column per variable, filled from the data below
  dat <- data.frame(county = cty)
  
  # Fill the table from the data.
  # Blank counts become 0; other blanks get the state median so PCA can run.
  # A variable that is blank for the whole state (or has no spread) can't be
  # scored, so it is marked unusable.
  unusable  <- character(0)
  n_imputed <- 0
  if (length(cty) > 0) {
    for (src in srcs) {
      for (v in names(src$map)) {
        x    <- apply_tr(src$rows[[ src$map[[v]] ]], v)
        miss <- is.na(x)
        if (all(miss)) {
          unusable <- c(unusable, v)
          dat[[v]] <- x
          next
        }
        if (v %in% src$counts) {
          x[miss] <- 0
        } else {
          x[miss]   <- median(x, na.rm = TRUE)
          n_imputed <- n_imputed + sum(miss)
        }
        dat[[v]] <- x
        if (!isTRUE(sd(x) > 0)) unusable <- c(unusable, v)
      }
    }
  }
  
  # County information for the About page (raw values, before any filling)
  fmt_n <- function(x) format(x, big.mark = ",", trim = TRUE)
  # (the capitals columns are already percentages, so no x100 here)
  info <- data.frame(
    County                     = cty,
    Households                 = fmt_n(r_use[["num_households"]]),
    `Homeownership (%)`        = round(r_use[[ cc_col_map$Social[["Homeownership rate"]] ]], 1),
    `Bachelor's or higher (%)` = round(r_use[[ cc_col_map$Human[["Share with bachelor's degree or higher"]] ]], 1),
    `Uninsured (%)`            = round(r_use[[ cc_col_map$Human[["Share uninsured"]] ]], 1),
    check.names = FALSE
  )
  
  # Data-quality warnings for the app (small samples, estimated or modeled values)
  low  <- !is.na(r_use$low_reliability) & as.logical(r_use$low_reliability)
  note <- ifelse(is.na(r_use$data_quality_note), "", r_use$data_quality_note)
  flags <- data.frame(County = cty, low = low, note = note, stringsAsFactors = FALSE)
  
  list(name        = tools::toTitleCase(key),
       map         = m,
       counties    = cty,
       data        = dat,
       county_info = info,
       flags       = flags,
       unusable    = unusable,
       n_imputed   = n_imputed)
}

state_data <- lapply(state_keys, build_state)
names(state_data) <- state_keys

# Only offer states that matched at least one county in the CSV
# (Connecticut drops out only if ct_planning_regions.csv is missing: the CSV uses planning regions)
state_data    <- Filter(function(st) length(st$counties) > 0, state_data)
state_choices <- setNames(names(state_data), tools::toTitleCase(names(state_data)))

# Calculate capital scores

rescale <- function(x) {
  if (max(x) == min(x)) return(rep(50, length(x)))
  # clamp: floating-point rounding can give 100.00000000000001, which the 0-100 map palettes reject
  pmin(pmax(100 * (x - min(x)) / (max(x) - min(x)), 0), 100)
}

# First principal component of the chosen variables (used by every tab).
# "Bad" variables are flipped first so a higher score always means more capital.
# Returns the raw (not yet rescaled) score for every row, and each variable's contribution.
score_capital <- function(dat, vars) {
  dat <- dat[, vars, drop = FALSE]
  neg <- intersect(vars, reverse_vars)
  if (length(neg) > 0) dat[neg] <- -dat[neg]
  pca  <- prcomp(dat, scale. = TRUE)
  load <- pca$rotation[, 1]
  flip <- if (sum(load) < 0) -1 else 1
  load <- flip * load
  list(score   = as.numeric(as.matrix(scale(dat)) %*% load),
       contrib = load^2,   # squared loading: each variable's share of the component (sums to 1)
       pca     = pca,      # kept so the biplot can reuse the same fit
       flip    = flip)
}

# National data for the Compare tab: every county in one table (no per-state split),
# so a single PCA can score counties on a common scale across state lines.
nat <- big
nat$label <- fix_label(big$County)
nat$low   <- !is.na(big$low_reliability) & as.logical(big$low_reliability)
nat$note  <- ifelse(is.na(big$data_quality_note), "", big$data_quality_note)

nat_dat <- data.frame(label = nat$label, stringsAsFactors = FALSE)
for (v in names(col_map)) nat_dat[[v]] <- big[[col_map[[v]]]]
for (v in names(cc_map_flat)) {
  x  <- apply_tr(big[[ cc_map_flat[[v]] ]], v)
  if (v %in% count_vars) {
    x[is.na(x)] <- 0                                                       # no monitoring = 0
  } else {
    sm <- ave(x, big$state_key, FUN = function(z) median(z, na.rm = TRUE))   # state median first
    x[is.na(x)] <- sm[is.na(x)]
  }
  nat_dat[[v]] <- x
}
nat_vars <- setdiff(names(nat_dat), "label")
for (v in nat_vars) {                          # any remaining blank gets the national median
  x <- nat_dat[[v]]
  if (!all(is.na(x))) x[is.na(x)] <- median(x, na.rm = TRUE)
  nat_dat[[v]] <- x
}
# variables that can't be scored nationally (all blank or no spread)
nat_unusable <- nat_vars[vapply(nat_vars, function(v) {
  x <- nat_dat[[v]]
  all(is.na(x)) || !isTRUE(sd(x, na.rm = TRUE) > 0)
}, logical(1))]

nat_caps <- capital_info$capital

# National map: every state's polygons (Connecticut as planning regions) in one "map" object.
nat_x      <- head(unlist(lapply(state_data, function(st) c(st$map$x, NA)), use.names = FALSE), -1)
nat_y      <- head(unlist(lapply(state_data, function(st) c(st$map$y, NA)), use.names = FALSE), -1)
nat_poly_label <- unlist(lapply(state_data, function(st) st$map$label), use.names = FALSE)
nat_poly_names <- unlist(lapply(state_data, function(st) st$map$names), use.names = FALSE)
na_pos     <- c(0L, which(is.na(nat_x)), length(nat_x) + 1L)
poly_start <- na_pos[-length(na_pos)] + 1L
poly_end   <- na_pos[-1] - 1L
# safety check: if the polygon bookkeeping doesn't line up, the Compare map is switched off
compare_map_ok <- length(poly_start) == length(nat_poly_label)
nat_map <- structure(list(x = nat_x, y = nat_y,
                          range = c(range(nat_x, na.rm = TRUE), range(nat_y, na.rm = TRUE)),
                          names = nat_poly_names), class = "map")

# A "map" object containing only the polygons in idx
sub_map <- function(idx) {
  xs <- unlist(lapply(idx, function(i) c(nat_x[poly_start[i]:poly_end[i]], NA)))
  ys <- unlist(lapply(idx, function(i) c(nat_y[poly_start[i]:poly_end[i]], NA)))
  xs <- head(xs, -1); ys <- head(ys, -1)
  structure(list(x = xs, y = ys,
                 range = c(range(xs, na.rm = TRUE), range(ys, na.rm = TRUE)),
                 names = nat_poly_names[idx]), class = "map")
}

# Home page

# Fill these in: they appear in the Home page footer
app_partner  <- "Champlain Valley Office of Economic Opportunity (CVOEO)"
app_authors  <- "Katie Chiappetta and Skylar Wong"
app_advisors <- "Stephanie Davison and Alex Lyford"
app_cite     <- "Chiappetta, K., & Wong, S."   # authors as they appear in the citation
app_year     <- "2026"
app_url      <- "[URL]"
app_contact  <- "alyford@middlebury.edu"
app_updated  <- "December 14, 2026"

# Optional: put a screenshot of the Index Explorer at www/explorer_screenshot.png
# (a "www" folder next to app.R) and it replaces the placeholder box on the Home page.
has_screenshot <- file.exists(file.path("www", "explorer_screenshot.png"))

# Example variables shown on each capital's card
capital_examples <- c(
  Financial = "Income, poverty, SNAP, bank deposits",
  Built     = "Internet access, hospitals, transit, parks",
  Political = "Voter turnout, political contributions",
  Social    = "Homeownership, long-term residents, associations, nonprofits",
  Natural   = "Water area, farmland, soil quality, soil carbon",
  Human     = "Degrees, employment, health insurance",
  Cultural  = "Diversity, arts workers, museums"
)

# One color per capital, used only on the Home page (the strip under the title and the capital list)
capital_colors <- c(Financial = "#2f6b5a", Built = "#707b86", Political = "#7b3f61",
                    Social = "#3c7aa3", Natural = "#6a8f3a", Human = "#b4544a",
                    Cultural = "#c2952f")

home_css <- "
.home { --ink: #1f2a2e; --muted: #5d6a6e; --rule: #d9dfdc; --band: #eef2ef;
        --green: #2e7d6b; --green-dark: #22604f;
        font-family: 'Public Sans', 'Helvetica Neue', Arial, sans-serif;
        max-width: 1080px; margin: 0 auto; padding: 8px 20px 48px;
        color: var(--ink); font-size: 16px; line-height: 1.6; }
.home h1, .home h2, .home h3 { font-family: inherit; color: var(--ink); }
.home h1 { font-size: 46px; font-weight: 700; line-height: 1.08; letter-spacing: -0.02em;
           margin: 0 0 20px; }
.home h2 { font-size: 24px; font-weight: 700; line-height: 1.2; letter-spacing: -0.01em;
           margin: 0 0 8px; }
.home h3 { font-size: 17px; font-weight: 600; line-height: 1.3; margin: 0 0 4px; }
.home p { margin: 0 0 10px; }
.home ul, .home ol { padding-left: 20px; margin: 0 0 10px; }
.home li { margin-bottom: 6px; }
.home a, .home a:hover { color: var(--green-dark); text-decoration: underline;
                         text-underline-offset: 3px; }
.home a:focus-visible, .home .btn:focus-visible, .home summary:focus-visible {
  outline: 2px solid var(--green); outline-offset: 3px; }
.cc-muted { color: var(--muted); font-size: 14px; }

/* Title area */
.cc-hero { max-width: 760px; padding-top: 32px; }
.cc-lead { font-size: 18px; color: #3d4a4e; max-width: 64ch; }
.cc-method-link { margin: 6px 0 0; font-weight: 600; }
.cc-actions { display: flex; flex-wrap: wrap; align-items: center; gap: 8px 24px; margin-top: 22px; }
.home .btn.cc-btn { background: none; border: none; box-shadow: none; padding: 10px 0;
                    font-weight: 600; color: var(--green-dark); text-decoration: underline;
                    text-underline-offset: 3px; }
.home .btn.cc-btn:hover { color: var(--ink); }
.home .btn.cc-btn-primary { background: var(--green); color: #fff; text-decoration: none;
                            padding: 10px 20px; border-radius: 4px; }
.home .btn.cc-btn-primary:hover { background: var(--green-dark); color: #fff; }
.cc-figure { margin: 0; }
.cc-figure img { display: block; width: 100%; border: 1px solid var(--rule); }
.cc-placeholder { aspect-ratio: 4 / 3; background: var(--band); display: flex; align-items: center;
                  justify-content: center; text-align: center; padding: 24px;
                  color: var(--muted); font-size: 14px; }
.cc-figure figcaption { margin-top: 8px; color: var(--muted); font-size: 13px; }

/* The seven-capital strip */
.cc-mix { margin-top: 56px; }
.cc-mix-bar, .cc-mix-labels { display: flex; gap: 3px; }
.cc-mix-bar span { flex: 1; height: 16px; }
.cc-mix-labels span { flex: 1; margin-top: 8px; font-size: 13px; font-weight: 600; }
.home .cc-mix-note { margin: 12px 0 0; color: var(--muted); font-size: 14px; }

/* Sections: heading on the left, content on the right */
.cc-row { display: grid; grid-template-columns: 220px minmax(0, 1fr); gap: 40px;
          margin-top: 56px; padding-top: 40px; border-top: 1px solid var(--rule); }
.cc-row.cc-band { background: var(--band); padding: 36px 32px; }
.cc-row-intro { color: var(--muted); font-size: 14px; }

.cc-steps { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 28px 40px; }
.cc-step-n { display: block; font-size: 30px; font-weight: 700; line-height: 1;
             color: var(--green); margin-bottom: 10px; }

.cc-caps { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 28px 40px; }
.cc-swatch { display: inline-block; width: 12px; height: 12px; margin-right: 10px; }
.cc-cap p:last-child { margin-bottom: 0; }

.cc-pairs { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 24px 40px; }
.cc-pairs p { font-size: 15px; margin: 0; }

.cc-uses p { max-width: 62ch; }
.cc-uses h3 { margin-top: 24px; }

/* How-to guides: one line each, steps open on click */
.cc-item { border-top: 1px solid var(--rule); }
.cc-item:last-child { border-bottom: 1px solid var(--rule); }
.cc-item summary { list-style: none; cursor: pointer; padding: 14px 0;
                   display: grid; grid-template-columns: minmax(0, 1fr) auto; gap: 2px 24px; }
.cc-item summary::-webkit-details-marker { display: none; }
.cc-item-title { font-weight: 600; }
.cc-item-where { color: var(--muted); font-size: 14px; text-align: right; }
.cc-item-desc { color: var(--muted); font-size: 14px; }
.cc-item-toggle { color: var(--green-dark); font-size: 14px; font-weight: 600; text-align: right;
                  text-decoration: underline; text-underline-offset: 3px; }
.cc-item-toggle::before { content: 'Show guide'; }
.cc-item[open] .cc-item-toggle::before { content: 'Hide guide'; }
.cc-item ul { font-size: 15px; padding-bottom: 12px; max-width: 70ch; }

.cc-faq { margin-bottom: 14px; }
.cc-faq summary { display: list-item; cursor: pointer; font-weight: 600; }
.cc-faq p { margin: 6px 0 0 18px; font-size: 15px; max-width: 64ch; }

.cc-footer { margin-top: 88px; padding-top: 20px; border-top: 2px solid var(--ink);
             display: grid; grid-template-columns: repeat(3, minmax(0, 1fr)); gap: 32px;
             color: var(--muted); font-size: 14px; }
.cc-footer strong { display: block; color: var(--ink); margin-bottom: 4px; }

@media (max-width: 800px) {
  .home h1 { font-size: 34px; }
  .cc-hero, .cc-row, .cc-steps, .cc-caps, .cc-pairs, .cc-footer { grid-template-columns: 1fr; }
  .cc-hero { gap: 28px; }
  .cc-row { gap: 12px; margin-top: 40px; padding-top: 28px; }
  .cc-row.cc-band { padding: 28px 20px; }
  .cc-mix-labels { display: none; }
}
"

# A Home page section: heading (and an optional note) on the left, content on the right
home_section <- function(title, ..., intro = NULL, band = FALSE) {
  tags$section(class = if (band) "cc-row cc-band" else "cc-row",
               div(h2(title), if (!is.null(intro)) p(class = "cc-row-intro", intro)),
               div(...))
}

# One how-to guide: a title, and bullets that open on click
guide_item <- function(title, bullets) {
  tags$details(class = "cc-item",
               tags$summary(span(class = "cc-item-title", title),
                            span(class = "cc-item-toggle")),
               tags$ul(lapply(bullets, tags$li)))
}

faq_item <- function(q, a, open = FALSE) {
  tags$details(class = "cc-faq", open = if (open) NA else NULL, tags$summary(q), p(a))
}

home_tab <- tabPanel("Home",
                     tags$head(tags$link(rel = "stylesheet",
                                         href = "https://fonts.googleapis.com/css2?family=Public+Sans:wght@400;600;700&display=swap")),
                     div(class = "home",
                         
                         # Title area
                         div(class = "cc-hero",
                             h1("Community Capitals Index"),
                             p(class = "cc-lead",
                               "The index builds on the Community Capitals Framework (CCF), developed by Flora et al. in the early 2000s to explain how seven capitals interact and shape communities. The seven capitals in the CCF framework are Built, Cultural, Financial, Human, Natural, Political, and Social."),
                             p(class = "cc-lead",
                               "The CCF has traditionally been qualitative, relying on focus groups and community research. Our work builds on existing efforts to measure it numerically, so counties across the US can be compared. Each capital is scored using several variables. Financial capital, for example, includes measures such as median household income and bank deposits."),
                             p(class = "cc-method-link", actionLink("go_about", "Read the full methodology")),
                             div(class = "cc-actions",
                                 actionButton("go_explorer", "Explore a state", class = "cc-btn cc-btn-primary"),
                                 actionButton("go_compare", "Compare counties", class = "cc-btn"),
                                 actionButton("go_lookup", "Find counties by score", class = "cc-btn"),
                                 actionButton("go_deep", "Dig into one capital", class = "cc-btn"))
                         ),
                         
                         # The seven capitals as one strip, equally weighted (the default)
                         div(class = "cc-mix",
                             div(class = "cc-mix-bar", role = "img",
                                 `aria-label` = "The seven capitals, each with an equal share of the index",
                                 lapply(capital_info$capital, function(cap)
                                   span(title = cap, style = paste0("background:", capital_colors[[cap]], ";")))),
                             div(class = "cc-mix-labels", `aria-hidden` = "true",
                                 lapply(capital_info$capital, span)),
                             p(class = "cc-mix-note",
                               "Each capital starts with an equal share of the overall index. Move the sliders on the
            Index Explorer to change the mix.")
                         ),
                         
                         # Overview
                         home_section("Features",
                                      div(class = "cc-pairs", style = "margin-top:16px;",
                                          div(h3("Index Explorer"),
                                              p("Compare counties at the state level based on user-inputted weights for each capital.")),
                                          div(h3("Capital Deep Dive"),
                                              p("Learn more about the variables underlying each capital and select the relevant ones for the user\u2019s research question (results propagate to the Index Explorer!).")),
                                          div(h3("Compare Counties"),
                                              p("Compare counties across all states. The CCIs generated on this tab will be different from the CCIs found on the Index Explorer.")),
                                          div(h3("County Lookup"),
                                              p("Search for counties that fit user-determined criteria.")))
                         ),
                         
                         # The seven capitals
                         home_section("The seven capitals",
                                      div(class = "cc-caps",
                                          lapply(seq_len(nrow(capital_info)), function(i) {
                                            cap <- capital_info$capital[i]
                                            div(class = "cc-cap",
                                                h3(span(class = "cc-swatch", style = paste0("background:", capital_colors[[cap]], ";")), cap),
                                                p(capital_info$description[i]),
                                                p(class = "cc-muted", capital_examples[[cap]]))
                                          }),
                                          div(class = "cc-cap",
                                              h3(actionLink("go_about_vars", "Full variable list and sources")),
                                              p(class = "cc-muted", "Every variable, its source, and how it is calculated, on the
                  Methodology tab.")))
                         ),
                         
                         # How-to guides
                         home_section("How-to guides",
                                      intro = "Open a guide to read it.",
                                      div(
                                        guide_item("Using the Index Explorer tab",
                                                   list("Select a state",
                                                        "Adjust sliders to change how heavily each capital contributes to the final index - the default is equal weighting for all capitals",
                                                        tagList(strong("Interpreting results:"), " how you use the results from the Index Explorer will ultimately depend on your research question and how you weighted the capitals. It is important to note that the rankings provided are statewide, relative to counties within that state, not counties nationwide. To see a nationwide ranking, see the Compare Counties tab."))),
                                        guide_item("Using the Capital Deep Dive tab",
                                                   list("Select a capital",
                                                        "Select the variables of interest - the results will populate through to the Index Explorer and Compare Counties tab (i.e. deselecting a variable will change how the final index is calculated and represented on the maps in the Index Explorer and Compare Counties tabs).",
                                                        tagList(strong("View variable contribution:"), " the loading from that principal component, squared. Variable contribution tells us how much each variable drives that specific component."),
                                                        "Individual capital rankings (independent of the six other capitals), relative to other counties in the state")),
                                        guide_item("Using the Compare Counties tab",
                                                   list("Generate county index scores across state lines (not the same as the CCI scores found on the Index Explorer) and visualize how each county\u2019s capital scores compare to each other.",
                                                        "Select up to eight counties at a time to compare")),
                                        guide_item("Using the County Lookup tab",
                                                   list("Filter counties for specific search criteria based on their individual capital scores.",
                                                        "For example, only show counties with social capital greater than 60 and political capital approximately (within 5 points) equal to 70. The counties that fit that search criteria will populate on the map and below, where the user can download the results.")))
                         ),
                         
                         # Footer
                         div(class = "cc-footer",
                             div(strong("About this tool"),
                                 p(paste0("Built for Middlebury College's STAT 711 (Statistical Consulting) with ", app_partner, ".")),
                                 p(paste0("Created by ", app_authors, ", with guidance and assistance from ", app_advisors, ".")),
                                 p(paste0("Last updated ", app_updated, ". Data through 2025."))),
                             div(strong("How to cite"),
                                 p(paste0(app_cite, " (", app_year, "). Community Capitals Index [Shiny app]. ", app_url))),
                             div(strong("Contact"),
                                 p(paste("Questions or feedback:", app_contact))))
                     )
)

# UI

# ==============================================================================
# "The Seven Capitals" subtab (Methodology > The Seven Capitals)
# What each capital typically represents, in MLA style: in-text (Author page)
# citations and an alphabetical Works Cited list with hanging indents.
# The essay text comes from "The Seven Community Capitals" (K. Chiappetta).
# ==============================================================================

capitals_css <- "
.cap-essay { max-width: 820px; margin: 0 auto 48px; font-size: 16px; line-height: 1.7; color: #1f2a2e; }
.cap-essay h2 { margin-top: 8px; }
.cap-essay h3 { margin-top: 34px; display: flex; align-items: center; gap: 10px; }
.cap-essay .cap-swatch { display: inline-block; width: 14px; height: 14px; border-radius: 2px; flex: none; }
.cap-essay .cap-vars { background: #f4f7f5; border-left: 4px solid; border-radius: 4px;
                       padding: 10px 16px; margin: 4px 0 8px; font-size: 15px; line-height: 1.55; }
.cap-essay .cap-vars-title { font-weight: 700; margin-bottom: 4px; }
.cap-essay .cap-vars ul { margin: 0; padding-left: 20px; }
.cap-essay figure { margin: 28px auto 30px; max-width: 480px; }
.cap-essay figure svg { display: block; width: 100%; height: auto; }
.cap-essay figcaption { font-size: 14px; color: #3d4a4e; margin-top: 8px; }
.cap-essay .works-cited h2 { text-align: center; margin-top: 48px; }
.cap-essay .works-cited p { padding-left: 0.5in; text-indent: -0.5in; margin-bottom: 12px; }
"

capitals_intro <- c(
  "The Community Capitals Framework (CCF) describes a community's assets as seven types of capital: natural, cultural, human, social, political, financial, and built (see fig. 1). Flora and colleagues first proposed it in 1992 after noticing that communities succeeding at sustainable development were investing in these capitals (Ringwood and Watson 260). Rather than treating a community as a set of problems, the framework takes stock of what a place already has to build on (Taylor et al. 64). Some researchers group the capitals differently; Schmit et al., for example, work with six and treat political capital as a special form of social capital (2-3).",
  "The capitals do not operate in isolation. Gains in one can feed others in an upward spiral, while a shock such as a factory closure can set off a downward spiral that drains human, financial, and eventually built capital (Ringwood and Watson 263). Overemphasizing a single capital can also leave a community decapitalized in the others (Cruz et al. 2). Taylor et al. note that communities with a healthy balance across the capitals tend to have stronger, more resilient local economies (64).",
  "Because the capitals are concepts rather than things that can be counted directly, every study measures them through stand-in variables, and there is no agreed set (Ringwood and Watson 264; Taylor et al. 64). For each capital below, a second paragraph describes how the studies this index draws on have measured it, and a box lists the variables used here."
)

capitals_essay <- list(
  Natural = list(
    text = "Natural capital is the environmental base of a place: land, water, climate, biodiversity, and natural beauty (Ringwood and Watson 262-63). It includes renewable resources like ecosystems and nonrenewable ones like minerals and fossil fuels (Schmit et al. 3). It feeds other capitals, becoming financial capital through mining or logging and attracting new residents, while land-use policy shapes it in turn (Ringwood and Watson 263). Its economic payoff varies: it was tied to more direct-to-consumer farm sales in metro counties (Schmit et al. 10) but played little role in rural job growth (Taylor et al. 71-72).",
    studies = "Studies measure natural capital in different ways. Ringwood and Watson use the parts of the USDA natural amenities scale (climate, sunshine, humidity, topography, and water area) along with air pollution days, the share of land in farms, crop sales per acre, and federal land (270). Schmit et al. focus on prime farmland, land under conservation easements or programs, and national forest acreage (4-5), while Cruz et al. use fine particulate air pollution, land not protected from development, and water area (3). Taylor et al. combine irrigated farmland with the natural amenities scale (65)."),
  Cultural = list(
    text = "Cultural capital is how a community sees the world: its values, identity, and sense of what change is possible (Ringwood and Watson 261). It is passed on through families, schools, and religious communities and expressed in shared traditions and customs (Ringwood and Watson 261). It can be tangible, such as museums and heritage sites, or intangible, such as beliefs and ethnic traditions (Schmit et al. 3). The dominant group's values often receive the most validation (Ringwood and Watson 261-62). Cultural capital was among the strongest predictors of county job growth (Taylor et al. 68).",
    studies = "Ringwood and Watson measure cultural capital through museums, the artistic share of the workforce, household size, religious adherence, and how closely business owners reflect the local population (267-68). Schmit et al. use museums, public libraries, creative-industry businesses, arts jobs, and racial diversity (4). Cruz et al. look at the share of residents who are people of color or foreign-born, limited-English households, and household size (3-4), and Taylor et al. count arts venues, museums, and historical sites alongside the non-white and non-native-English-speaking shares of the population and the share of family households (65)."),
  Human = list(
    text = "Human capital is the health, education, skills, and talents of a community's people, and how these help them earn a living and contribute locally (Ringwood and Watson 262). It is often equated with formal education, but experience-based skills count too, and poor health keeps knowledge from being put to use (Ringwood and Watson 262). In rural areas, many skill-based jobs do not require a college degree (Cruz et al. 3). Along with cultural capital, human capital had the strongest positive link to job growth (Taylor et al. 68).",
    studies = "Ringwood and Watson measure human capital through high school and bachelor's completion, dropout rates, labor force participation, the working-age share of the population, health insurance, and health outcomes such as obesity, diabetes, and life expectancy (269). Cruz et al. use employment, the share with only a high school diploma (chosen to reflect rural job markets), and the uninsured rate (3). Schmit et al. pair bachelor's degrees and insurance with county health scores, food security, and primary care doctors (4), while Taylor et al. use high school test scores, bachelor's degrees, and uninsured adults (65)."),
  Social = list(
    text = "Social capital is the trust, reciprocity, and networks that let people act together (Ringwood and Watson 261). Bonding capital links people with similar backgrounds; bridging capital connects different groups to each other and to outsiders. Communities need both, since bonding alone can turn a group inward (Ringwood and Watson 261). Strong ties can also carry heavy obligations (Schmit et al. 3). Social capital was linked to slower job growth in metro counties but faster growth in rural ones, making it especially valuable in rural places (Taylor et al. 71-72).",
    studies = "Ringwood and Watson measure social capital through membership associations, nonprofits, crime rates, homeownership, residential stability, the share of residents born in their state, ethnic fractionalization, and family households (265-67). Cruz et al. use separate indexes of bonding and bridging ties (3). Schmit et al. count social establishments and nonprofits and also include voter turnout and census response (5), and Taylor et al. rely on existing indexes of social capital, economic connectedness, and social cohesiveness (65)."),
  Political = list(
    text = "Political capital is a community's ability to turn shared values into the rules that govern how resources are used and distributed (Ringwood and Watson 262). It works through voting, connections, and participation, and includes how much a community can influence and help carry out policy decisions (Cruz et al. 3). Power is rarely shared evenly and tends to mirror the dominant culture (Ringwood and Watson 262). A key piece, a community's ability to draw support from well-connected outsiders, is especially hard to capture (Taylor et al. 71).",
    studies = "Ringwood and Watson measure political capital through voter turnout, census response, political contributions (both the number and the dollar amount), and political organizations (269). Cruz et al. use ties between residents and government institutions, known as linking social capital, and whether a census tract overlaps Indigenous lands (3). Taylor et al. use a civic engagement index and census response (65)."),
  Financial = list(
    text = "Financial capital is a community's money and wealth: savings, credit, donations, philanthropy, and income (Ringwood and Watson 262). It is the most “mobile” capital, easily directed toward business or community development (Ringwood and Watson 262). It does not create well-being on its own but can be invested in the other capitals (Schmit et al. 3). Net worth reflects true wealth better than income does (Schmit et al. 2). Rural places high in financial capital had the lowest social vulnerability (Cruz et al. 5).",
    studies = "Ringwood and Watson measure financial capital through dividends, interest, and bank deposits per person, and they leave out income because education and other capitals shape it (270). Schmit et al. use local government cash net of debt, bank deposits, and homes owned without a mortgage (4). Cruz et al. use household income, homeownership, poverty, households without a vehicle, public assistance, and internet access (4), and Taylor et al. count financial institutions and small business loans (65)."),
  Built = list(
    text = "Built capital is the human-made infrastructure that supports production and quality of life, including water and waste systems, transportation, and telecommunications (Ringwood and Watson 263). Examples range from roads and broadband to schools, hospitals, housing, and parks. Well-maintained infrastructure helps communities keep and attract development (Schmit et al. 2), and it works best when the other capitals are also strong (Ringwood and Watson 263). Built capital was linked to job growth, but not to population or income growth (Taylor et al. 68, 70).",
    studies = "Ringwood and Watson measure built capital through airports, Amtrak lines and stations, road miles, housing units, hospitals, and broadband coverage (270). Schmit et al. use manufacturing businesses, broadband access, and distance to interstate highways (4). Cruz et al. look at homes lacking complete plumbing, distance to a health clinic, walkability, jobs within a 45-minute drive, and public schools (3), and Taylor et al. use road and rail miles, the age of the housing stock, household broadband, and airports (65).")
)

capitals_works_cited <- list(
  HTML(paste0("Cruz, Jennifer L., et al. “Reconceptualizing Rurality: Exploring Community Capital to Identify Distinct Rural Classes in the United States.” ", "<i>SSM - Population Health</i>", ", vol. 29, 2025, article 101729, https://doi.org/10.1016/j.ssmph.2024.101729.")),
  HTML(paste0("Emery, Mary, and Cornelia Flora. \u201cSpiraling-Up: Mapping Community Transformation with Community Capitals Framework.\u201d ", "<i>Community Development</i>", ", vol. 37, no. 1, 2006, pp. 19-35.")),
  HTML(paste0("Ringwood, Lauren, and Philip Watson. “Jointly Modeling the Community Capitals and Their Influence on Economic Resilience.” ", "<i>The Review of Regional Studies</i>", ", vol. 53, no. 3, 2023, pp. 259-95, https://doi.org/10.52324/001c.91739.")),
  HTML(paste0("Schmit, Todd M., et al. “Measuring Stocks of Community Wealth and Their Association with Food Systems Efforts in Rural and Urban Places.” ", "<i>Food Policy</i>", ", vol. 102, 2021, article 102119, https://doi.org/10.1016/j.foodpol.2021.102119.")),
  HTML(paste0("Taylor, Raquel, et al. “The Role of Community Capital in Rural Renewal.” ", "<i>Local Development &amp; Society</i>", ", vol. 6, no. 1, 2025, pp. 60-79, https://doi.org/10.1080/26883597.2023.2258453."))
)

# Fig. 1: the CCF as originally visualized by Emery and Flora (2006):
# seven overlapping capitals around the outcomes they support
capitals_figure <- function() {
  caps <- c("Built", "Political", "Financial", "Human", "Cultural", "Social", "Natural")  # clockwise from top
  cx <- 300; cy <- 300; R <- 150; r <- 112
  ang <- (-90 + (seq_along(caps) - 1) * 360 / 7) * pi / 180
  circles <- paste(sprintf('<circle cx="%.1f" cy="%.1f" r="%d" fill="#2f6a52" fill-opacity="0.82"/>',
                           cx + R * cos(ang), cy + R * sin(ang), r), collapse = "")
  labels <- paste(sprintf(paste0('<text x="%.1f" y="%.1f" text-anchor="middle" fill="#ffffff" font-size="23">',
                                 '<tspan x="%.1f" dy="-0.2em">%s</tspan><tspan x="%.1f" dy="1.15em">Capital</tspan></text>'),
                          cx + 192 * cos(ang), cy + 192 * sin(ang),
                          cx + 192 * cos(ang), caps, cx + 192 * cos(ang)), collapse = "")
  hang <- (-90 + (0:6) * 360 / 7) * pi / 180
  hept <- paste(sprintf("%.1f,%.1f", cx + 92 * cos(hang), cy + 92 * sin(hang)), collapse = " ")
  centre <- paste0('<polygon points="', hept, '" fill="#aec6ca"/>',
                   '<text text-anchor="middle" fill="#1f2a2e" font-size="15">',
                   '<tspan x="300" y="276">Economic Security</tspan>',
                   '<tspan x="300" y="306">Social Inclusion</tspan>',
                   '<tspan x="300" y="336">Healthy Ecosystem</tspan></text>')
  svg <- paste0('<svg viewBox="0 0 600 600" role="img" font-family="Georgia, \'Times New Roman\', serif" ',
                'aria-label="Seven overlapping circles, one for each community capital, surround a centre ',
                'labelled economic security, social inclusion, and healthy ecosystem.">',
                circles, labels, centre, '</svg>')
  tags$figure(HTML(svg),
              tags$figcaption("Fig. 1. The Community Capitals Framework as originally visualized by Emery and Flora; ",
                              "the seven capitals overlap and together support economic security, social inclusion, ",
                              "and a healthy ecosystem."))
}

# numbers under ten written out, as MLA style prefers
n_words <- function(n) {
  w <- c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine")
  if (n >= 1 && n <= 9) w[n] else as.character(n)
}

capitals_tab_ui <- function() {
  div(class = "cap-essay",
      tags$style(HTML(capitals_css)),
      h2("The Seven Community Capitals"),
      h4("Overview: The Community Capitals Framework"),
      p(capitals_intro[1]),
      capitals_figure(),
      lapply(capitals_intro[-1], p),
      lapply(names(capitals_essay), function(cap) {
        ce   <- capitals_essay[[cap]]
        vars <- var_info$variable[var_info$capital == cap]   # what this index actually uses
        tagList(
          h3(span(class = "cap-swatch", style = paste0("background:", capital_colors[[cap]], ";")),
             paste(cap, "Capital")),
          p(ce$text),
          p(ce$studies),
          # the variables this index uses, in a callout edged in the capital's Home page color
          div(class = "cap-vars", style = paste0("border-left-color:", capital_colors[[cap]], ";"),
              div(class = "cap-vars-title",
                  paste0("Variables in this index (", length(vars), ")")),
              tags$ul(lapply(vars, tags$li)))
        )
      }),
      div(class = "works-cited",
          h2("Works Cited"),
          lapply(capitals_works_cited, p))
  )
}

# ======================== end of Seven Capitals subtab ========================

ui <- navbarPage(
  "Community Capitals",
  id = "nav",
  header = tags$head(tags$style(HTML(home_css))),
  
  home_tab,
  
  # Index explorer
  tabPanel("Index Explorer",
           div(style = "background-color:#2e7d6b; color:white; padding:15px; margin-bottom:15px; border-radius:5px;",
               h3(textOutput("header_title", inline = TRUE)),
               p("Adjust the weights for each capital on the left to see how the overall index changes across counties.
        Hover over a county to see its index value and ranking. See the Home tab for how-to guides and the
        Methodology tab for methodology."),
               uiOutput("data_note")
           ),
           
           uiOutput("reliability_note"),
           
           fluidRow(
             column(4,
                    selectInput("state", "State", choices = state_choices, selected = "vermont"),
                    wellPanel(
                      h4("Capital Weights"),
                      lapply(capital_info$capital, function(cap) {
                        sliderInput(paste0("w_", cap), cap, min = 0, max = 1,
                                    value = round(1 / 7, 2), step = 0.01)
                      }),
                      actionButton("reset", "Reset to equal weights"),
                      br(), br(),
                      h5("Weights used (rescaled to add to 1):"),
                      tableOutput("weight_table")
                    )
             ),
             column(8,
                    tags$style(".leaflet-container { background: white; }"),
                    leafletOutput("map", height = 650),
                    br(),
                    uiOutput("flag_table_ui")
             )
           )
  ),
  
  # Capital deep dive
  tabPanel("Capital Deep Dive",
           div(style = "background-color:#2e7d6b; color:white; padding:15px; margin-bottom:15px; border-radius:5px;",
               fluidRow(
                 column(8, h3(textOutput("cap_title", inline = TRUE)),
                        p(textOutput("cap_description"))),
                 column(4, selectInput("deep_cap", "Choose a capital",
                                       choices = capital_info$capital))
               )
           ),
           sidebarLayout(
             sidebarPanel(width = 4,
                          h4(textOutput("mini_map_title", inline = TRUE)),
                          leafletOutput("mini_map", height = 300),
                          br(),
                          h4("Variables"),
                          p("Uncheck a variable to drop it. The capital score, contributions, and index will update."),
                          p(em(textOutput("cap_status", inline = TRUE))),
                          lapply(capital_info$capital, function(cap) {
                            vars <- var_info$variable[var_info$capital == cap]
                            conditionalPanel(
                              condition = sprintf("input.deep_cap == '%s'", cap),
                              checkboxGroupInput(paste0("inc_", cap), NULL,
                                                 choices = vars, selected = vars)
                            )
                          }),
                          actionButton("include_all", "Select all variables")
             ),
             mainPanel(width = 8,
                       h4("Variable Contribution"),
                       plotOutput("contrib_plot", height = "auto"),
                       tableOutput("var_table"),
                       h4(textOutput("county_plot_title", inline = TRUE)),
                       plotOutput("county_plot", height = 300),
                       
                       h4(textOutput("biplot_title", inline = TRUE)),
                       p(em("The counties picked here only mark positions on this plot. They do not change any score,
                            map, ranking, or the PCA itself (it always uses every county in the state).")),
                       fluidRow(
                         column(12, selectizeInput("bp_counties", "Counties to show (type to add up to 8)",
                                                   choices = NULL, multiple = TRUE, width = "100%",
                                                   options = list(maxItems = 8,
                                                                  placeholder = "Search for counties...")))
                       ),
                       plotOutput("biplot", height = 480),
                       p(em(textOutput("biplot_note", inline = TRUE)))
             )
           ),
           br(), br()
  ),
  # Compare counties (any counties, any states)
  tabPanel("Compare Counties",
           div(style = "background-color:#2e7d6b; color:white; padding:15px; margin-bottom:15px; border-radius:5px;",
               h3("County Comparison"),
               p("Pick any counties, in any state, and only those counties are colored on the map. Scores on this tab
        come from one national PCA (all counties together, rescaled 0-100), so they are comparable across state
        lines. They will differ from the within-state scores on the Index Explorer.")
           ),
           fluidRow(
             column(4,
                    wellPanel(
                      h4("Counties to compare"),
                      selectizeInput("cmp_counties", "Counties to show (type to add up to 8)",
                                     choices = NULL, multiple = TRUE, width = "100%",
                                     options = list(maxItems = 8, maxOptions = 100,
                                                    placeholder = "Search for counties..."))
                    ),
                    wellPanel(
                      h4("Capital Weights"),
                      lapply(nat_caps, function(cap) {
                        sliderInput(paste0("cw_", cap), cap, min = 0, max = 1,
                                    value = round(1 / length(nat_caps), 2), step = 0.01)
                      }),
                      actionButton("cmp_reset", "Reset to equal weights"),
                      p(em("Variables used are the ones checked on the Capital Deep Dive tab."))
                    )
             ),
             column(8,
                    leafletOutput("cmp_map", height = 480),
                    uiOutput("cmp_unmapped"),
                    br(),
                    h4("Index and rankings"),
                    tableOutput("cmp_table"),
                    h4("Capital Index Scores (0-100, national)"),
                    plotOutput("cmp_plot", height = 320),
                    uiOutput("cmp_warn_ui")
             )
           ),
           br(), br()
  ),
  # County lookup (the reverse of Compare Counties: describe the scores, find the counties)
  tabPanel("County Lookup",
           div(style = "background-color:#2e7d6b; color:white; padding:15px; margin-bottom:15px; border-radius:5px;",
               h3("County Lookup"),
               p("Not sure which counties or states to look at? Describe the capital scores you are interested in and
        every matching county in the country is colored on the map and listed below. Scores here come from the same
        national PCA as Compare Counties (all counties together, rescaled 0-100), so they will differ from the
        within-state scores on the Index Explorer."),
               p(em("Variables used are the ones checked on the Capital Deep Dive tab."))
           ),
           tags$style(HTML("
             .lk-row { display:flex; flex-wrap:wrap; align-items:center; gap:12px; background:#fff;
                       border:1px solid #d9dfdc; border-left:4px solid #2e7d6b; border-radius:5px;
                       padding:10px 14px; margin-bottom:10px; }
             .lk-cap { font-weight:600; min-width:170px; }
             .lk-field .form-group { margin-bottom:0; }
             .lk-between { display:flex; align-items:center; gap:10px; }
             .lk-unit { color:#5d6a6e; font-size:13px; }
           ")),
           wellPanel(
             h4("Search criteria"),
             selectizeInput("lk_caps", "Show me counties with... (pick the capitals you care about)",
                            choices = capital_info$capital, multiple = TRUE, width = "100%",
                            options = list(maxItems = length(capital_info$capital),
                                           placeholder = "Choose one or more capitals...")),
             # one bar per capital; each bar appears when its capital is picked and keeps its own condition
             lapply(capital_info$capital, function(cap) {
               conditionalPanel(
                 sprintf("input.lk_caps && input.lk_caps.indexOf('%s') >= 0", cap),
                 div(class = "lk-row",
                     div(class = "lk-cap", paste(cap, "capital score is")),
                     div(class = "lk-field",
                         selectInput(paste0("lk_op_", cap), NULL, width = "160px", selected = "gt",
                                     choices = c("greater than" = "gt", "less than" = "lt",
                                                 "approximately" = "approx", "between" = "between"))),
                     conditionalPanel(
                       sprintf("input.lk_op_%s != 'between'", cap),
                       div(class = "lk-field",
                           numericInput(paste0("lk_val_", cap), NULL, value = 75,
                                        min = 0, max = 100, step = 1, width = "90px"))),
                     conditionalPanel(
                       sprintf("input.lk_op_%s == 'between'", cap),
                       div(class = "lk-field lk-between",
                           numericInput(paste0("lk_lo_", cap), NULL, value = 25,
                                        min = 0, max = 100, step = 1, width = "90px"),
                           span("and"),
                           numericInput(paste0("lk_hi_", cap), NULL, value = 75,
                                        min = 0, max = 100, step = 1, width = "90px"))),
                     span(class = "lk-unit", "(score 0-100)")))
             }),
             conditionalPanel("input.lk_caps && input.lk_caps.length > 1",
                              radioButtons("lk_match", "A county must meet...",
                                           choices = c("all of the conditions" = "all", "any of the conditions" = "any"),
                                           inline = TRUE)),
             p(em("Approximately means within 5 points either way."))
           ),
           uiOutput("lk_summary"),
           leafletOutput("lk_map", height = 480),
           uiOutput("lk_unmapped"),
           br(),
           uiOutput("lk_table_ui"),
           br(), br()
  ),
  # Methodology and reference
  tabPanel("Methodology",
           withMathJax(),
           tabsetPanel(id = "method_tabs",
                       tabPanel("Overview", br(),
                                fluidRow(
                                  column(10, offset = 1,
                                         h2("Methodology"),
                                         p("The Community Capitals Index (CCI) scores US counties on seven kinds of community strength,
          then combines those scores using weights you choose. Our process is summarized in five stages:"),
                                         tags$ol(
                                           tags$li("Reviewed literature on the Community Capitals Framework (CCF)."),
                                           tags$li("Reviewed quantitative approaches to the CCF."),
                                           tags$li("Adopted variables identified by Ringwood and Watson."),
                                           tags$li("Collected county data, mostly from 2024."),
                                           tags$li("Used principal component analysis (PCA) to score each capital.")),
                                         
                                         h3("Research into existing literature"),
                                         p("The CCF, developed by Flora and colleagues, describes communities through seven interacting
          capitals: built, cultural, financial, human, natural, political and social. It has traditionally
          been applied through qualitative methods such as focus groups."),
                                         p("Our approach draws on three efforts to measure the capitals with data:"),
                                         tags$ul(
                                           tags$li("Ringwood and Watson (2023) used factor analysis and structural equation modeling (SEM) to link the capitals to economic resilience."),
                                           tags$li("Schmit et al. (2021) built capital indices using PCA."),
                                           tags$li("Taylor et al. (2023) built indices from public data to study job growth.")),
                                         
                                         h3("Variables and data"),
                                         p("We based our variable selection on Ringwood and Watson\u2019s final model. We did not run our own
          factor analysis or SEM. We collected newer data, mostly from 2024, while their indicators largely
          date from 2000\u20132009."),
                                         tags$table(class = "table table-striped table-condensed",
                                                    tags$thead(tags$tr(tags$th("Capital"), tags$th("Indicators in Ringwood and Watson\u2019s model"))),
                                                    tags$tbody(
                                                      tags$tr(tags$td("Built"), tags$td("Airport proximity, air-taxi airports, Amtrak miles and stations, road miles, housing density, broadband coverage")),
                                                      tags$tr(tags$td("Cultural"), tags$td("Ethnic enfranchisement, proprietor-to-wage employment ratio, household size, religious adherence, museums, artistic workforce")),
                                                      tags$tr(tags$td("Financial"), tags$td("Dividends per capita, interest per capita")),
                                                      tags$tr(tags$td("Human"), tags$td("Labor force participation, working-age share, education and dropout rates, uninsured adults, obesity, diabetes, mortality, physical activity, life expectancy")),
                                                      tags$tr(tags$td("Natural"), tags$td("Climate, topography, water area, air pollution days, farmland, crop value, federal land")),
                                                      tags$tr(tags$td("Political"), tags$td("Voter participation, census response rate, political contributions")),
                                                      tags$tr(tags$td("Social"), tags$td("Membership and nonprofit organizations, crime, residential stability, native-born to state, homeownership, ethnic fractionalization, family households")))),
                                         
                                         h3("The CCI\u2019s variables"),
                                         p("Every variable the CCI uses, with its source and how it is calculated:"),
                                         tableOutput("source_table"),
                                         
                                         h3("Descriptions of the capitals"),
                                         tableOutput("cap_desc_table"),
                                         
                                         h3("Scoring and the final index"),
                                         p(strong("Capital scores. "), "We run a separate PCA on the variables within each capital. PCA condenses
          related variables into a smaller number of summary measures, which we use to score each county on
          that capital."),
                                         p(em("New to PCA? The ", actionLink("go_pca_walk", "Understanding PCA"),
                                              " subtab walks through it step by step, with pictures.")),
                                         tableOutput("method_table"),
                                         p(strong("Final index. "), "You set a weight for each capital based on your research question. The CCI is
          the weighted average of the seven capital scores:"),
                                         p(r"($$\mathrm{CCI}_c = \frac{\sum_{k=1}^{7} w_k S_{ck}}{\sum_{k=1}^{7} w_k}$$)"),
                                         p("Here, ", em("S"), " is the score of county ", em("c"), " on capital ", em("k"),
                                           ", and ", em("w"), " is the weight you give that capital. Each capital score is rescaled from
          0 to 100."),
                                         
                                         h3("Data quality"),
                                         p("Some county values are estimates. Small counties have noisy survey and election data, so
          turnout is smoothed toward the state average, a few implausible values (for example eligible-voter
          counts inflated by prisons or military bases) were recomputed from households, and some missing values
          (such as open space in Alaska and Hawaii) were modeled. Counties with any estimated or small-sample
          value carry a warning on the Index Explorer tab and may not be entirely accurate."),
                                         
                                         h3(textOutput("county_heading", inline = TRUE)),
                                         tableOutput("county_table"),
                                         
                                         h3("References"),
                                         tags$ul(
                                           tags$li("Flora, C. B., Flora, J. L., & Fey, S. (2004). ", em("Rural Communities: Legacy and Change"),
                                                   " (2nd ed.). Westview Press."),
                                           tags$li("Ringwood, L., & Watson, P. (2023). Jointly Modeling the Community Capitals and Their Influence on Economic Resilience. ",
                                                   em("Review of Regional Studies"), ", 53(3), 259\u2013295. ",
                                                   tags$a(href = "https://doi.org/10.52324/001c.91739", target = "_blank",
                                                          "https://doi.org/10.52324/001c.91739")),
                                           tags$li("Schmit, T. M., Jablonski, B. B. R., Bonanno, A., & Johnson, T. G. (2021). Measuring stocks of community wealth and their association with food systems efforts in rural and urban places. ",
                                                   em("Food Policy"), ", 102, 102119, 1\u201315. ",
                                                   tags$a(href = "https://doi.org/10.1016/j.foodpol.2021.102119", target = "_blank",
                                                          "https://doi.org/10.1016/j.foodpol.2021.102119")),
                                           tags$li("Taylor, R., Van Leuven, A. J., & Robinson, S. (2023). The role of community capital in rural renewal. ",
                                                   em("Local Development & Society"), ", 6(1), 60\u201370. ",
                                                   tags$a(href = "https://doi.org/10.1080/26883597.2023.2258453", target = "_blank",
                                                          "https://doi.org/10.1080/26883597.2023.2258453"))),
                                         br()
                                  )
                                )
                       ),  # end of Overview subtab
                       
                       # What each capital represents, MLA style (code just above the UI)
                       tabPanel("The Seven Capitals", br(), capitals_tab_ui()),
                       
                       # Step-by-step explanation of PCA and biplots (code near the top of this file)
                       tabPanel("Understanding PCA", br(), pcaWalkthroughUI("pca_walk"))
           )     # end of tabsetPanel
  )
)

# Server

server <- function(input, output, session) {
  
  # "Addison" -> "Addison County"; parishes and independent cities keep their own name
  county_label <- function(x) {
    # names in the merged CSV already end in "County", "Parish", etc.; only bare map names get one added
    ifelse(grepl("(County|Parish|Borough|Census Area|Municipality|city|City|Planning Region)$", x),
           x, paste(x, "County"))
  }
  
  # HTML note added to hover labels for counties with a data warning
  flag_html <- function(note) {
    ifelse(is.na(note) | note == "", "",
           paste0("<br><span style='color:#b45309'>&#9888; ",
                  gsub("; ", "<br>&#9888; ", htmltools::htmlEscape(note), fixed = TRUE),
                  "</span>"))
  }
  
  # Home page buttons jump to the other tabs
  observeEvent(input$go_explorer, updateNavbarPage(session, "nav", selected = "Index Explorer"))
  observeEvent(input$go_deep,     updateNavbarPage(session, "nav", selected = "Capital Deep Dive"))
  observeEvent(input$go_compare,  updateNavbarPage(session, "nav", selected = "Compare Counties"))
  observeEvent(input$go_lookup,   updateNavbarPage(session, "nav", selected = "County Lookup"))
  # links to the Methodology tab open its Overview subtab
  go_method <- function(sub = "Overview") {
    updateNavbarPage(session, "nav", selected = "Methodology")
    updateTabsetPanel(session, "method_tabs", selected = sub)
  }
  observeEvent(input$go_about,      go_method())
  observeEvent(input$go_about_vars, go_method())
  observeEvent(input$go_pca_walk,   go_method("Understanding PCA"))
  
  # Methodology > Understanding PCA walkthrough (Vermont, Human capital measures)
  pcaWalkthroughServer("pca_walk", data = big, state = "Vermont")
  
  # the selected state's counties, map, and data
  sel_state <- reactive({ state_data[[req(input$state)]] })
  
  output$header_title <- renderText({
    paste("Community Capitals Index for", sel_state()$name, "Counties")
  })
  
  output$data_note <- renderUI({
    st  <- sel_state()
    msg <- character(0)
    if (st$n_imputed > 0) {
      msg <- c(msg, paste0(st$n_imputed, " missing values were filled with the state median."))
    }
    if (length(st$unusable) > 0) {
      msg <- c(msg, paste0("Not available for this state: ", paste(st$unusable, collapse = "; "), "."))
    }
    if (length(msg) == 0) return(NULL)
    p(em(paste(msg, collapse = " ")))
  })
  
  output$reliability_note <- renderUI({
    st <- sel_state()
    n  <- sum(st$flags$low)
    if (n == 0) return(NULL)
    div(style = "background-color:#fff3cd; color:#664d03; border:1px solid #ffecb5; padding:10px 15px; margin-bottom:15px; border-radius:5px;",
        strong("Data warning: "),
        paste0(n, " of ", nrow(st$flags), " counties in ", st$name,
               " have values based on small samples or estimated/modeled data, so their scores may not be entirely accurate. ",
               "These counties are listed below the map, and their hover labels include a note."))
  })
  
  output$flag_table_ui <- renderUI({
    fl <- sel_state()$flags
    if (!any(fl$low)) return(NULL)
    tagList(h4("Counties with data warnings"),
            div(style = "max-height:260px; overflow-y:auto;", tableOutput("flag_table")))
  })
  
  output$flag_table <- renderTable({
    fl <- sel_state()$flags
    fl <- fl[fl$low, , drop = FALSE]
    data.frame(County = county_label(fl$County), Warning = fl$note)
  })
  
  # weights + index
  weights <- reactive({
    w <- sapply(capital_info$capital, function(cap) input[[paste0("w_", cap)]])
    if (sum(w) == 0) w <- rep(1, length(w))   # avoid dividing by zero
    w / sum(w)
  })
  
  observeEvent(input$reset, {
    for (cap in capital_info$capital) {
      updateSliderInput(session, paste0("w_", cap), value = round(1 / 7, 2))
    }
  })
  
  output$weight_table <- renderTable({
    data.frame(Capital = capital_info$capital, Weight = round(weights(), 3))
  })
  
  # which variables are currently checked for a capital
  included_vars <- function(cap) {
    v <- input[[paste0("inc_", cap)]]
    if (is.null(v)) character(0) else v
  }
  
  # checked variables that this state actually has data for
  usable_vars <- function(cap) {
    v <- included_vars(cap)
    v[!v %in% sel_state()$unusable]
  }
  
  # recompute every capital score from the selected variables
  capital_calc <- reactive({
    st     <- sel_state()
    scores <- data.frame(county = st$counties)
    n      <- length(st$counties)
    contribs <- list()
    
    for (cap in capital_info$capital) {
      vars   <- usable_vars(cap)
      method <- capital_info$method[capital_info$capital == cap]
      min_n  <- if (method == "PCA") 2 else 1
      
      if (length(vars) < min_n) {
        scores[[cap]] <- rep(NA_real_, n)
        contribs[[cap]] <- data.frame(Variable = character(0),
                                      Source = character(0),
                                      Contribution = numeric(0))
        next
      }
      
      dat <- st$data[, vars, drop = FALSE]
      
      if (method == "PCA") {
        sc      <- score_capital(st$data, vars)   # shared with the Compare tab
        score   <- sc$score
        contrib <- sc$contrib
      } else {
        score <- rowMeans(scale(dat))
        contrib <- rep(1 / length(vars), length(vars))
      }
      
      scores[[cap]] <- rescale(as.numeric(score))
      contribs[[cap]] <- data.frame(
        Variable = vars,
        Source = var_info$source[match(vars, var_info$variable)],
        Contribution = round(contrib, 3)
      )
    }
    list(scores = scores, contributions = contribs)
  })
  
  # overall index, leaving out capitals with no score and renormalizing weights
  index_data <- reactive({
    cs   <- capital_calc()$scores
    caps <- capital_info$capital
    w    <- weights()
    
    ok <- caps[sapply(caps, function(cp) !all(is.na(cs[[cp]])))]
    
    df <- cs
    if (length(ok) == 0) {
      df$index <- NA_real_
    } else {
      w_ok <- w[caps %in% ok]
      if (sum(w_ok) == 0) w_ok <- rep(1, length(ok))
      w_ok <- w_ok / sum(w_ok)
      df$index <- as.numeric(as.matrix(df[, ok, drop = FALSE]) %*% w_ok)
    }
    df$rank <- rank(-df$index, ties.method = "min")
    df
  })
  
  # map: base layer, zoomed to whichever state is selected
  output$map <- renderLeaflet({
    # No tile layer: the county polygons are drawn from the maps package,
    # so no basemap (or API key) is needed.
    # Map is fixed in place: no dragging or zooming (it still zooms to the
    # selected state automatically, and hover labels still work)
    leaflet(options = leafletOptions(attributionControl = FALSE,
                                     zoomControl = FALSE,
                                     dragging = FALSE,
                                     scrollWheelZoom = FALSE,
                                     doubleClickZoom = FALSE,
                                     touchZoom = FALSE,
                                     boxZoom = FALSE,
                                     keyboard = FALSE)) %>%
      setView(lng = -96, lat = 38, zoom = 4)
  })
  
  # The map only exists once its tab has been opened (Home is the first tab), so the
  # two observers below wait for that; otherwise their updates would be lost.
  observe({
    req(input$nav == "Index Explorer")
    rng <- sel_state()$map$range
    leafletProxy("map") %>% fitBounds(rng[1], rng[3], rng[2], rng[4])
  })
  
  # map: county colors and labels, redrawn when the state or index changes
  observe({
    req(input$nav == "Index Explorer")
    st  <- sel_state()
    df  <- index_data()
    matched <- match(st$map$county, df$county)
    vals  <- df$index[matched]
    ranks <- df$rank[matched]
    fnote <- st$flags$note[match(st$map$county, st$flags$County)]
    
    pal <- colorNumeric("YlGn", domain = df$index, na.color = "#d9d9d9")
    
    nm <- county_label(st$map$county)
    labels <- ifelse(is.na(matched),
                     paste0("<b>", nm, "</b><br>No data"),
                     paste0("<b>", nm, "</b><br>",
                            "Index value: ", round(vals, 1), "<br>",
                            "Ranking: ", ranks, " of ", nrow(df), flag_html(fnote)))
    
    leafletProxy("map") %>%
      clearShapes() %>%
      clearControls() %>%
      addPolygons(data = st$map,
                  fillColor = pal(vals), fillOpacity = 0.8,
                  color = "white", weight = 1,
                  label = lapply(labels, HTML),
                  highlightOptions = highlightOptions(weight = 3, color = "#333",
                                                      bringToFront = TRUE)) %>%
      addLegend(pal = pal, values = df$index, title = "Index", position = "bottomright")
  })
  
  # deep dive: mini map of the selected capital's score, redrawn whenever
  # the capital or its checked variables change. Locked in place like the main map.
  output$mini_map_title <- renderText({ paste(current_cap(), "Capital Score by County") })
  
  output$mini_map <- renderLeaflet({
    st     <- sel_state()
    cs     <- capital_calc()$scores
    scores <- cs[[current_cap()]][match(st$map$county, cs$county)]
    rng    <- st$map$range
    fnote  <- st$flags$note[match(st$map$county, st$flags$County)]
    
    m <- leaflet(options = leafletOptions(attributionControl = FALSE,
                                          zoomControl = FALSE,
                                          dragging = FALSE,
                                          scrollWheelZoom = FALSE,
                                          doubleClickZoom = FALSE,
                                          touchZoom = FALSE,
                                          boxZoom = FALSE,
                                          keyboard = FALSE)) %>%
      fitBounds(rng[1], rng[3], rng[2], rng[4])
    
    nm <- county_label(st$map$county)
    if (all(is.na(scores))) {
      # not enough variables checked: grey counties
      return(m %>% addPolygons(data = st$map, fillColor = "#cccccc", fillOpacity = 0.8,
                               color = "white", weight = 1,
                               label = paste0(nm, ": not enough variables selected")))
    }
    
    pal <- colorNumeric("YlGn", domain = c(0, 100), na.color = "#d9d9d9")
    labels <- ifelse(is.na(scores),
                     paste0("<b>", nm, "</b><br>No data"),
                     paste0("<b>", nm, "</b><br>",
                            current_cap(), " score: ", round(scores, 1), flag_html(fnote)))
    m %>%
      addPolygons(data = st$map,
                  fillColor = pal(scores), fillOpacity = 0.8,
                  color = "white", weight = 1,
                  label = lapply(labels, HTML),
                  highlightOptions = highlightOptions(weight = 3, color = "#333",
                                                      bringToFront = TRUE)) %>%
      addLegend(pal = pal, values = c(0, 100), title = "Score", position = "bottomright")
  })
  
  # deep dive: capital chosen from the dropdown
  current_cap <- reactive({ req(input$deep_cap) })
  
  output$cap_title <- renderText({ paste(current_cap(), "Capital:", sel_state()$name) })
  output$cap_description <- renderText({
    capital_info$description[capital_info$capital == current_cap()]
  })
  output$county_plot_title <- renderText({
    paste(current_cap(), "Capital Score by County (0-100)")
  })
  
  output$cap_status <- renderText({
    cap    <- current_cap()
    n      <- length(usable_vars(cap))
    all_v  <- var_info$variable[var_info$capital == cap]
    total  <- sum(!all_v %in% sel_state()$unusable)
    method <- capital_info$method[capital_info$capital == cap]
    min_n  <- if (method == "PCA") 2 else 1
    extra  <- if (total < length(all_v)) {
      paste0(" (", length(all_v) - total, " variable(s) have no usable data for this state.)")
    } else ""
    if (n < min_n) {
      paste0("Only ", n, " of ", total, " variables selected. At least ", min_n,
             " needed, so this capital is left out of the index.", extra)
    } else {
      paste0(n, " of ", total, " variables included.", extra)
    }
  })
  
  observeEvent(input$include_all, {
    cap <- current_cap()
    updateCheckboxGroupInput(session, paste0("inc_", cap),
                             selected = var_info$variable[var_info$capital == cap])
  })
  
  output$var_table <- renderTable({
    capital_calc()$contributions[[current_cap()]]
  }, digits = 3)
  
  output$contrib_plot <- renderPlot({
    ct <- capital_calc()$contributions[[current_cap()]]
    shiny::validate(shiny::need(nrow(ct) > 0, "Not enough variables selected for this capital."))
    par(mar = c(4, 24, 1, 1))   # room for long variable names
    barplot(rev(ct$Contribution), names.arg = rev(ct$Variable), horiz = TRUE,
            las = 1, col = "#2e7d6b", xlab = "Contribution", cex.names = 0.8)
  }, height = function() {
    # taller when many variables are checked (Natural has the most)
    max(300, 24 * length(usable_vars(current_cap())) + 60)
  })
  
  output$county_plot <- renderPlot({
    cs     <- capital_calc()$scores
    scores <- cs[[current_cap()]]
    shiny::validate(shiny::need(!all(is.na(scores)), "Not enough variables selected for this capital."))
    ord <- order(scores, decreasing = TRUE)
    par(mar = c(7, 4, 1, 1))
    barplot(scores[ord], names.arg = cs$county[ord], las = 2,
            col = "#8bc4a8", ylab = "Score", ylim = c(0, 100))
  })
  
  
  # deep dive biplot. The picked counties are purely visual: nothing else reads input$bp_counties.
  observeEvent(sel_state(), {
    cty <- sel_state()$counties
    updateSelectizeInput(session, "bp_counties", choices = cty,
                         selected = cty[1])   # start with one county; the user types to add more
  })
  
  # the same PCA the capital score uses (all counties in the state, checked variables)
  bp_fit <- reactive({
    st   <- sel_state()
    vars <- usable_vars(current_cap())
    shiny::validate(shiny::need(length(vars) >= 2, "Not enough variables selected for this capital."))
    shiny::validate(shiny::need(nrow(st$data) >= 3, "Not enough counties in this state for a biplot."))
    list(sc = score_capital(st$data, vars), vars = vars)
  })
  
  output$biplot_title <- renderText({
    paste(current_cap(), "Biplot:", sel_state()$name, "counties")
  })
  
  output$biplot_note <- renderText({
    n   <- length(sel_state()$counties)
    msg <- paste("Right = more capital (PC1 is the score used in the index). Up/down (PC2) is a second pattern",
                 "that is not scored. Arrows point toward higher values of a variable; variables marked reversed",
                 "are flipped so that pointing right is always good. Gray dots are every county in the state.")
    if (n < 8) {
      msg <- paste(msg, "This state has only", n, "counties, so the biplot is not very reliable.")
    }
    msg
  })
  
  output$biplot <- renderPlot({
    fit  <- bp_fit()
    st   <- sel_state()
    pca  <- fit$sc$pca
    flip <- fit$sc$flip
    pc1  <- pca$x[, 1] * flip
    pc2  <- pca$x[, 2]
    ld   <- cbind(pca$rotation[, 1] * flip, pca$rotation[, 2])
    ve   <- 100 * pca$sdev^2 / sum(pca$sdev^2)
    
    # arrows scaled so the longest reaches about 80% of the county cloud
    k  <- 0.8 * min(max(abs(pc1)) / max(max(abs(ld[, 1])), 1e-9),
                    max(abs(pc2)) / max(max(abs(ld[, 2])), 1e-9))
    ax <- ld[, 1] * k
    ay <- ld[, 2] * k
    xl <- range(c(pc1, ax, 0)); yl <- range(c(pc2, ay, 0))
    xl <- xl + c(-1, 1) * 0.08 * diff(xl); yl <- yl + c(-1, 1) * 0.08 * diff(yl)
    
    pick <- intersect(input$bp_counties, st$counties)   # just a highlight, nothing else uses it
    i    <- match(pick, st$counties)
    cols <- hcl.colors(max(length(pick), 1), "Dark 3")
    
    # ggplot2 + ggrepel: arrow labels and county labels share ONE repel layer,
    # so they push away from each other as well as from the points and arrow tips
    pts  <- data.frame(pc1 = pc1, pc2 = pc2)
    arr  <- data.frame(xend = ax, yend = ay)
    sel  <- data.frame(pc1 = pc1[i], pc2 = pc2[i], fill = cols[seq_along(pick)])
    lab_df <- rbind(
      data.frame(x = ax, y = ay, label = short_label(fit$vars),
                 color = "#1b5e4f", size = if (length(fit$vars) > 6) 3.3 else 3.8),
      data.frame(x = pc1[i], y = pc2[i], label = pick, color = "#111111", size = 4)
    )
    
    ggplot() +
      geom_hline(yintercept = 0, color = "grey88") +
      geom_vline(xintercept = 0, color = "grey88") +
      geom_point(data = pts, aes(pc1, pc2), color = "grey50", alpha = 0.35, size = 1.8) +
      geom_segment(data = arr, aes(x = 0, y = 0, xend = xend, yend = yend),
                   color = "#2e7d6b", linewidth = 0.8,
                   arrow = arrow(length = unit(0.08, "inches"))) +
      geom_point(data = sel, aes(pc1, pc2, fill = fill), shape = 21, color = "black", size = 4.5) +
      geom_text_repel(data = lab_df, aes(x, y, label = label, color = color, size = size),
                      fontface = "bold", bg.color = "white", bg.r = 0.15,   # white halo
                      box.padding = 0.4, point.padding = 0.3,
                      min.segment.length = 0.2, segment.color = "grey60",
                      max.overlaps = Inf, seed = 42) +
      scale_fill_identity() + scale_color_identity() + scale_size_identity() +
      coord_cartesian(xlim = xl, ylim = yl) +
      labs(x = sprintf("PC1: the capital score (%.0f%% of variance)", ve[1]),
           y = sprintf("PC2: second pattern, not scored (%.0f%%)", ve[2])) +
      theme_minimal(base_size = 13) +
      theme(panel.grid = element_blank(), axis.line = element_line(color = "grey40"))
  })
  
  # cover page tables
  output$cap_desc_table <- renderTable({
    data.frame(Capital = capital_info$capital, Description = capital_info$description)
  })
  
  output$method_table <- renderTable({
    data.frame(Capital = capital_info$capital, Method = capital_info$method,
               Notes = capital_info$notes)
  })
  
  output$source_table <- renderTable({
    data.frame(Capital = var_info$capital, Variable = var_info$variable,
               Source = var_info$source, Definition = var_info$definition)
  })
  
  output$county_heading <- renderText({
    paste("County Information:", sel_state()$name)
  })
  
  output$county_table <- renderTable({ sel_state()$county_info })
  
  
  # Compare Counties tab
  
  # county choices are sent from the server because there are ~3,000 of them
  updateSelectizeInput(session, "cmp_counties", choices = sort(nat$label), server = TRUE)
  
  # the counties currently picked (repeats dropped)
  cmp_sel <- reactive({
    unique(input$cmp_counties)
  })
  
  cmp_weights <- reactive({
    vapply(nat_caps, function(cap) {
      x <- input[[paste0("cw_", cap)]]
      if (is.null(x)) 1 / length(nat_caps) else x
    }, numeric(1))
  })
  
  observeEvent(input$cmp_reset, {
    for (cap in nat_caps) {
      updateSliderInput(session, paste0("cw_", cap), value = round(1 / length(nat_caps), 2))
    }
  })
  
  # national capital scores for every county (one PCA per capital, rescaled 0-100 across the nation)
  nat_calc <- reactive({
    scores <- data.frame(label = nat$label, stringsAsFactors = FALSE)
    for (cap in nat_caps) {
      vars <- included_vars(cap)
      vars <- vars[!vars %in% nat_unusable]
      if (length(vars) < 2) {
        scores[[cap]] <- NA_real_
        next
      }
      scores[[cap]] <- rescale(score_capital(nat_dat, vars)$score)
    }
    scores
  })
  
  # national index and national rank
  nat_index <- reactive({
    cs <- nat_calc()
    w  <- cmp_weights()
    ok <- nat_caps[vapply(nat_caps, function(cp) !all(is.na(cs[[cp]])), logical(1))]
    if (length(ok) == 0) {
      cs$index <- NA_real_
    } else {
      w_ok <- w[ok]
      if (sum(w_ok) == 0) w_ok <- rep(1, length(ok))
      w_ok <- w_ok / sum(w_ok)
      cs$index <- pmin(pmax(as.numeric(as.matrix(cs[, ok, drop = FALSE]) %*% w_ok), 0), 100)
    }
    cs$rank_nat <- rank(-cs$index, ties.method = "min")
    cs
  })
  
  # the picked counties, ranked among themselves
  cmp_data <- reactive({
    sel <- cmp_sel()
    shiny::validate(shiny::need(length(sel) > 0, "Pick at least one county to compare."))
    d <- nat_index()
    d <- d[match(sel, d$label), , drop = FALSE]
    d$rank_sel <- rank(-d$index, ties.method = "min")
    d[order(d$rank_sel), , drop = FALSE]
  })
  
  # map: all counties gray, drawn once. Picked counties are colored on top.
  output$cmp_map <- renderLeaflet({
    m <- leaflet(options = leafletOptions(attributionControl = FALSE,
                                          zoomControl = FALSE,
                                          dragging = FALSE,
                                          scrollWheelZoom = FALSE,
                                          doubleClickZoom = FALSE,
                                          touchZoom = FALSE,
                                          boxZoom = FALSE,
                                          keyboard = FALSE)) %>%
      fitBounds(-125, 24, -66.5, 50)
    if (compare_map_ok) {
      m <- m %>% addPolygons(data = nat_map, fillColor = "#d9d9d9", fillOpacity = 1,
                             color = "white", weight = 0.4,
                             options = pathOptions(interactive = FALSE))
    }
    m
  })
  
  observe({
    sel   <- cmp_sel()
    proxy <- leafletProxy("cmp_map") %>% clearGroup("sel") %>% clearControls()
    idx   <- if (compare_map_ok) which(nat_poly_label %in% sel) else integer(0)
    if (length(idx) == 0) {
      proxy %>% fitBounds(-125, 24, -66.5, 50)
      return(invisible(NULL))
    }
    d    <- nat_index()
    lab  <- nat_poly_label[idx]
    r    <- match(lab, d$label)
    pick <- match(sel, d$label)
    prk  <- rank(-d$index[pick], ties.method = "min")
    rk   <- prk[match(lab, sel)]
    sm   <- sub_map(idx)
    pal  <- colorNumeric("YlGn", domain = c(0, 100), na.color = "#d9d9d9")
    labels <- paste0("<b>", lab, "</b><br>",
                     "Index value: ", round(d$index[r], 1), "<br>",
                     "Rank among picks: ", rk, " of ", length(sel), "<br>",
                     "National rank: ", d$rank_nat[r], " of ", nrow(d),
                     flag_html(nat$note[match(lab, nat$label)]))
    proxy %>%
      addPolygons(data = sm, group = "sel",
                  fillColor = pal(d$index[r]), fillOpacity = 0.95,
                  color = "#333", weight = 1.5,
                  label = lapply(labels, HTML),
                  highlightOptions = highlightOptions(weight = 3, color = "#000",
                                                      bringToFront = TRUE)) %>%
      addLegend(pal = pal, values = c(0, 100), title = "Index (national)", position = "bottomright") %>%
      fitBounds(sm$range[1], sm$range[3], sm$range[2], sm$range[4], options = list(maxZoom = 7))
  })
  
  output$cmp_unmapped <- renderUI({
    sel  <- cmp_sel()
    miss <- if (compare_map_ok) setdiff(sel, nat_poly_label) else sel
    if (length(miss) == 0) return(NULL)
    p(em("Not shown on the map (no outline available, for example Alaska and Hawaii): ",
         paste(miss, collapse = "; "), ". They are still in the table and chart."))
  })
  
  output$cmp_table <- renderTable({
    d <- cmp_data()
    caps <- nat_caps[vapply(nat_caps, function(cp) !all(is.na(d[[cp]])), logical(1))]
    out <- data.frame(Rank = d$rank_sel, County = d$label, Index = round(d$index, 1),
                      `National rank` = paste0(d$rank_nat, " of ", nrow(nat)),
                      check.names = FALSE, stringsAsFactors = FALSE)
    for (cap in caps) out[[cap]] <- round(d[[cap]], 1)
    out
  })
  
  output$cmp_plot <- renderPlot({
    d <- cmp_data()
    caps <- nat_caps[vapply(nat_caps, function(cp) !all(is.na(d[[cp]])), logical(1))]
    shiny::validate(shiny::need(length(caps) > 0, "Not enough variables selected for any capital."))
    mat <- as.matrix(d[, c(caps, "index"), drop = FALSE])
    rownames(mat) <- d$label
    colnames(mat) <- c(caps, "Overall")
    par(mar = c(4, 4, 1, 1))
    barplot(mat, beside = TRUE, col = hcl.colors(nrow(mat), "Dark 3"), ylim = c(0, 100),
            ylab = "Score", legend.text = rownames(mat),
            args.legend = list(x = "topright", cex = 0.8, bty = "n"))
  })
  
  output$cmp_warn_ui <- renderUI({
    sel <- cmp_sel()
    k   <- nat$low[match(sel, nat$label)]
    if (length(sel) == 0 || !any(k, na.rm = TRUE)) return(NULL)
    tagList(h4("Data warnings for these counties"), tableOutput("cmp_warn_table"))
  })
  
  output$cmp_warn_table <- renderTable({
    sel <- cmp_sel()
    r   <- match(sel, nat$label)
    r   <- r[!is.na(r) & nat$low[r]]
    data.frame(County = nat$label[r], Warning = nat$note[r], stringsAsFactors = FALSE)
  })
  
  
  # County Lookup tab: find counties by capital score (national scores, same as Compare Counties)
  
  # the condition typed into one capital's bar: operator plus one or two numbers (NULL if a box is blank)
  lk_cond <- function(cap) {
    op <- input[[paste0("lk_op_", cap)]]
    if (is.null(op)) return(NULL)
    if (op == "between") {
      lo <- input[[paste0("lk_lo_", cap)]]; hi <- input[[paste0("lk_hi_", cap)]]
      if (is.null(lo) || is.null(hi) || is.na(lo) || is.na(hi)) return(NULL)
      list(op = op, a = min(lo, hi), b = max(lo, hi))     # fine if typed in the wrong order
    } else {
      v1 <- input[[paste0("lk_val_", cap)]]
      if (is.null(v1) || is.na(v1)) return(NULL)
      list(op = op, a = v1, b = NA_real_)
    }
  }
  
  # TRUE where a score meets the condition ("approximately" = within 5 points either way)
  lk_pass <- function(x, cond) {
    out <- switch(cond$op,
                  gt      = x > cond$a,
                  lt      = x < cond$a,
                  approx  = abs(x - cond$a) <= 5,
                  between = x >= cond$a & x <= cond$b)
    out[is.na(out)] <- FALSE
    out
  }
  
  lk_desc <- function(cond) {
    switch(cond$op,
           gt      = paste("greater than", cond$a),
           lt      = paste("less than", cond$a),
           approx  = paste0("approximately ", cond$a, " (within 5 points)"),
           between = paste("between", cond$a, "and", cond$b))
  }
  
  # every county that meets the conditions, best first
  lk_results <- reactive({
    caps <- capital_info$capital[capital_info$capital %in% input$lk_caps]   # same order as the bars
    shiny::validate(shiny::need(length(caps) > 0, "Choose at least one capital to start your search."))
    conds <- setNames(lapply(caps, lk_cond), caps)
    blank <- caps[vapply(conds, is.null, logical(1))]
    shiny::validate(shiny::need(length(blank) == 0,
                                paste("Type a score between 0 and 100 for:", paste(blank, collapse = ", "))))
    cs  <- nat_calc()
    bad <- caps[vapply(caps, function(cp) all(is.na(cs[[cp]])), logical(1))]
    shiny::validate(shiny::need(length(bad) == 0,
                                paste("Not enough variables are checked on the Capital Deep Dive tab for:",
                                      paste(bad, collapse = ", "))))
    mode <- if (is.null(input$lk_match)) "all" else input$lk_match
    pass <- vapply(caps, function(cp) lk_pass(cs[[cp]], conds[[cp]]), logical(nrow(cs)))
    pass <- matrix(pass, nrow = nrow(cs))
    keep <- if (mode == "any") rowSums(pass) > 0 else rowSums(pass) == length(caps)
    cs$sel_mean <- rowMeans(cs[, caps, drop = FALSE])
    d <- cs[keep, , drop = FALSE]
    d <- d[order(-d$sel_mean), , drop = FALSE]
    list(d = d, caps = caps, conds = conds, mode = mode, n_total = nrow(cs))
  })
  
  output$lk_summary <- renderUI({
    r <- lk_results()
    parts <- vapply(r$caps, function(cp) paste0(cp, " score ", lk_desc(r$conds[[cp]])), character(1))
    p(strong(format(nrow(r$d), big.mark = ","), " of ", format(r$n_total, big.mark = ","), " counties"),
      paste0(" match: ", paste(parts, collapse = if (r$mode == "any") " or " else " and "), "."))
  })
  
  # map: all counties gray, drawn once. Matching counties are colored on top.
  output$lk_map <- renderLeaflet({
    m <- leaflet(options = leafletOptions(attributionControl = FALSE,
                                          zoomControl = FALSE,
                                          dragging = FALSE,
                                          scrollWheelZoom = FALSE,
                                          doubleClickZoom = FALSE,
                                          touchZoom = FALSE,
                                          boxZoom = FALSE,
                                          keyboard = FALSE)) %>%
      fitBounds(-125, 24, -66.5, 50)
    if (compare_map_ok) {
      m <- m %>% addPolygons(data = nat_map, fillColor = "#d9d9d9", fillOpacity = 1,
                             color = "white", weight = 0.4,
                             options = pathOptions(interactive = FALSE))
    }
    m
  })
  
  # (waits for the tab to be opened so the map exists, like the Index Explorer map)
  observe({
    req(input$nav == "County Lookup")
    proxy <- leafletProxy("lk_map") %>% clearGroup("sel") %>% clearControls()
    r     <- tryCatch(lk_results(), error = function(e) NULL)
    idx   <- if (!is.null(r) && compare_map_ok) which(nat_poly_label %in% r$d$label) else integer(0)
    if (length(idx) == 0) {
      proxy %>% fitBounds(-125, 24, -66.5, 50)
      return(invisible(NULL))
    }
    d   <- r$d
    lab <- nat_poly_label[idx]
    k   <- match(lab, d$label)
    sm  <- sub_map(idx)
    sc_txt <- vapply(k, function(j) {
      paste0(r$caps, " score: ", round(unlist(d[j, r$caps]), 1), collapse = "<br>")
    }, character(1))
    labels <- paste0("<b>", lab, "</b><br>", sc_txt,
                     flag_html(nat$note[match(lab, nat$label)]))
    proxy %>%
      addPolygons(data = sm, group = "sel",
                  fillColor = "#2e7d6b", fillOpacity = 0.9,      # one highlight color, no legend
                  color = "white", weight = 0.6,
                  label = lapply(labels, HTML),
                  highlightOptions = highlightOptions(weight = 3, color = "#000",
                                                      bringToFront = TRUE)) %>%
      fitBounds(sm$range[1], sm$range[3], sm$range[2], sm$range[4], options = list(maxZoom = 7))
  })
  
  output$lk_unmapped <- renderUI({
    r <- tryCatch(lk_results(), error = function(e) NULL)
    if (is.null(r)) return(NULL)
    miss <- if (compare_map_ok) setdiff(r$d$label, nat_poly_label) else r$d$label
    if (length(miss) == 0) return(NULL)
    p(em(length(miss), " matching ", if (length(miss) == 1) "county is" else "counties are",
         " not shown on the map (no outline available, for example Alaska and Hawaii) but ",
         if (length(miss) == 1) "is" else "are", " in the table below."))
  })
  
  output$lk_table_ui <- renderUI({
    r <- tryCatch(lk_results(), error = function(e) NULL)
    if (is.null(r) || nrow(r$d) == 0) return(NULL)
    tagList(h4("Matching counties"),
            p(em("The table starts sorted by the average of the selected capitals' scores, highest first. Click a column",
                 " heading to sort by it (click again to reverse), type in the search box to filter by county, state, or",
                 " warning, and use the buttons to download what you see. All scores are national (0-100).")),
            p(em(HTML("&#9888;"), " in the Warning column means that county's data has a caveat: a small sample, or an",
                 " estimated or adjusted value. Hover over it to see what. More under \"Data quality\" on the ",
                 actionLink("lk_go_home", "Methodology tab"), ".")),
            DT::DTOutput("lk_table"))
  })
  
  observeEvent(input$lk_go_home, go_method())
  
  # Results table: search box, click-to-sort headings, and CSV / Excel / PDF downloads.
  # (server = FALSE sends every row to the browser, so search, sorting, and downloads cover all matches)
  output$lk_table <- DT::renderDT({
    d   <- lk_results()$d
    i   <- match(d$label, nat$label)
    out <- data.frame(County = htmltools::htmlEscape(sub(", [^,]+$", "", d$label)),
                      State  = htmltools::htmlEscape(sub("^.*, ", "", d$label)),
                      stringsAsFactors = FALSE)
    for (cap in nat_caps) out[[cap]] <- round(d[[cap]], 1)
    # the Warning cell shows the county's note when you hover over it
    tip <- htmltools::htmlEscape(gsub("; ", "\n", nat$note[i], fixed = TRUE), attribute = TRUE)
    out$Warning <- ifelse(nat$low[i],
                          paste0("<span title=\"", tip, "\" style=\"cursor:help; color:#b45309; ",
                                 "border-bottom:1px dotted #b45309;\">&#9888; Yes</span>"),
                          "")
    # the note as plain text: hidden on screen, but searchable and included in the CSV / Excel downloads
    out[["Warning details"]] <- htmltools::htmlEscape(nat$note[i])
    n <- ncol(out)
    DT::datatable(
      out, rownames = FALSE, escape = FALSE, extensions = "Buttons", class = "compact stripe hover",
      options = list(
        dom = "Bfrtip", pageLength = 25, order = list(),     # order = list(): keep best-first until a heading is clicked
        columnDefs = list(list(targets = n - 1, visible = FALSE)),
        buttons = list(
          list(extend = "csv",   text = "Download CSV",   filename = "county_lookup",
               exportOptions = list(columns = 0:(n - 1))),
          list(extend = "excel", text = "Download Excel", filename = "county_lookup",
               title = "County Lookup results", exportOptions = list(columns = 0:(n - 1))),
          list(extend = "csv",   text = "Download TXT",   filename = "county_lookup",   # tab-separated text file
               extension = ".txt", fieldSeparator = "\t",
               exportOptions = list(columns = 0:(n - 1)))
        )
      )
    )
  }, server = FALSE)
}

shinyApp(ui, server)