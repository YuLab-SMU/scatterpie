library(ggplot2)
library(scatterpie)

poly_area <- function(px, py) {
    0.5 * abs(sum(px * c(py[-1L], py[1L]) - c(px[-1L], px[1L]) * py))
}

test_that("co-located pies retain independent 2*pi angular spans in wide and long formats (#36, #44)", {
    df <- data.frame(
        x = c(2.0, 2.0),
        y = c(3.0, 3.0),
        r = c(0.50, 0.25),
        A = c(0.75, 0.00),
        B = c(0.25, 0.30),
        C = c(0.00, 0.70)
    )
    p <- ggplot() +
        geom_scatterpie(aes(x = x, y = y, r = r), data = df, cols = c("A", "B", "C")) +
        coord_fixed()
    b <- ggplot_build(p)$data[[1]]

    ## 4 non-zero slices total (2 on outer pie, 2 on inner pie), not 6 merged slices
    expect_equal(length(unique(b$group)), 4L)

    rad <- sqrt((b$x - 2.0)^2 + (b$y - 3.0)^2)
    grp_r <- tapply(rad, b$group, max)
    grp_area <- vapply(split(seq_len(nrow(b)), b$group),
                       function(idx) poly_area(b$x[idx], b$y[idx]),
                       numeric(1))
    grp_theta <- 2 * grp_area / (grp_r^2)

    expect_equal(sum(grp_theta[abs(grp_r - 0.50) < 0.01]), 2 * pi, tolerance = 1e-3)
    expect_equal(sum(grp_theta[abs(grp_r - 0.25) < 0.01]), 2 * pi, tolerance = 1e-3)

    ## Equal-radius co-located pies in long format also stay independent 2*pi pies
    df_long <- rbind(
        data.frame(x = 1, y = 1, r = 0.4, cat = c("A", "B", "C"), value = c(1, 0, 0)),
        data.frame(x = 1, y = 1, r = 0.4, cat = c("A", "B", "C"), value = c(0.4, 0.6, 0))
    )
    p_long <- ggplot() +
        geom_scatterpie(aes(x = x, y = y, r = r), data = df_long,
                        cols = "cat", long_format = TRUE, label_radius = 1.1) +
        coord_fixed()
    b_long <- ggplot_build(p_long)
    ## 3 non-zero slices: 1 full circle (1.0) + 2 slices (0.4, 0.6)
    expect_equal(length(unique(b_long$data[[1]]$group)), 3L)
    lbls <- stats::na.omit(b_long$data[[2]]$label)
    expect_equal(sort(as.numeric(lbls)), c(0.4, 0.6, 1.0))
})

test_that("100% single-category solid pies omit the center-seam slit and drop 0-value slices (#44)", {
    df_pure <- data.frame(
        x = c(1, 3, 5),
        y = c(1, 1, 1),
        r = c(0.4, 0.4, 0.4),
        A = c(1, 0, 0),
        B = c(0, 1, 0),
        C = c(0, 0, 1)
    )
    p <- ggplot() +
        geom_scatterpie(aes(x = x, y = y, r = r), data = df_pure, cols = c("A", "B", "C")) +
        coord_fixed()
    b <- ggplot_build(p)$data[[1]]

    ## Exactly 3 polygons (1 per pure pie; 0-value slices dropped)
    expect_equal(length(unique(b$group)), 3L)

    ## Every vertex on each pure solid circle lies on the circumference (r = 0.4),
    ## with zero interior center vertex at r = 0 (eliminating the 12-o'clock radial slit)
    centers_x <- c(1, 3, 5)
    for (g in 1:3) {
        sub <- b[b$group == g, ]
        dists <- sqrt((sub$x - centers_x[g])^2 + (sub$y - 1)^2)
        expect_true(all(abs(dists - 0.4) < 1e-10))
    }
})

test_that("sorted_by_radius = TRUE uses a single ggplot2 layer in decreasing radius order", {
    set.seed(99)
    n <- 80L
    df <- data.frame(
        x = runif(n, 0, 10),
        y = runif(n, 0, 10),
        r = seq(0.1, 0.9, length.out = n),
        A = runif(n, 0.1, 1),
        B = runif(n, 0.1, 1),
        C = runif(n, 0.1, 1)
    )
    p <- ggplot() +
        geom_scatterpie(aes(x = x, y = y, r = r), data = df,
                        cols = c("A", "B", "C"), sorted_by_radius = TRUE)
    expect_length(p$layers, 1L)

    ## First group in layer data corresponds to largest radius (0.9), last to smallest (0.1)
    ly_df <- p$layers[[1]]$data
    expect_equal(ly_df$r[1L], 0.9)
    expect_equal(ly_df$r[nrow(ly_df)], 0.1)
})

test_that("single-row inputs, NA slice entries, donuts, bg circles, and faceting work cleanly", {
    d1 <- data.frame(x = 5, y = 5, A = 0.6, B = NA_real_, C = 0.4)
    p1 <- ggplot() +
        geom_scatterpie(aes(x = x, y = y), data = d1, cols = c("A", "B", "C"),
                        donut_radius = 0.45, bg_circle_radius = 1.2,
                        label_radius = 1.1, fontsize = 3)
    ## Zero warnings about unknown `fontsize` parameter on geom_circle
    expect_silent(b1 <- ggplot_build(p1))
    expect_equal(length(unique(b1$data[[2]]$group)), 2L)

    ## Faceting preserves per-panel pies even when coordinates match across panels
    df_fac <- data.frame(
        panel = c("P1", "P2"),
        x = c(1, 1),
        y = c(1, 1),
        r = c(0.3, 0.3),
        A = c(0.8, 0.2),
        B = c(0.2, 0.8)
    )
    p_fac <- ggplot(df_fac) +
        geom_scatterpie(aes(x = x, y = y, r = r), data = df_fac, cols = c("A", "B")) +
        facet_wrap(~ panel)
    b_fac <- ggplot_build(p_fac)$data[[1]]
    expect_equal(sort(unique(as.integer(b_fac$PANEL))), c(1L, 2L))
})

test_that("geom_scatterpie_legend omits 0-radius circles while honoring custom breaks (#41)", {
    for (rng in list(c(0.05, 0.48), c(0.08, 0.44), c(1, 95), c(2, 48), c(0.01, 0.24))) {
        ly <- geom_scatterpie_legend(rng, x = 0, y = 0, n = 4)
        radii <- ly[[1]]$data$r
        expect_true(all(radii > 0))
        expect_gte(length(radii), 2L)
    }

    ## Single constant positive radius
    ly_const <- geom_scatterpie_legend(c(0.3, 0.3), x = 0, y = 0, n = 4)
    expect_equal(ly_const[[1]]$data$r, 0.3)

    ## Explicit breaks argument is preserved verbatim
    ly_custom <- geom_scatterpie_legend(c(0.1, 0.5), x = 0, y = 0, breaks = c(0.15, 0.30, 0.45))
    expect_equal(ly_custom[[1]]$data$r, c(0.15, 0.30, 0.45))
})

test_that("100% pure donuts emit separate outer/inner subgroups with zero radial seam (#44)", {
    df_donut <- data.frame(
        x = c(0, 3),
        y = c(0, 0),
        r = c(0.8, 0.8),
        A = c(1.0, 0.5),
        B = c(0.0, 0.5)
    )
    p <- ggplot() +
        geom_scatterpie(aes(x = x, y = y, r = r), data = df_donut,
                        cols = c("A", "B"), donut_radius = 0.5) +
        coord_fixed()
    expect_silent(b <- ggplot_build(p)$data[[1]])
    expect_true("subgroup" %in% names(b))
    ## Pure donut (group 1) has 2 distinct closed ring subgroups; 50/50 slices (groups 2 & 3) have 1 each
    expect_equal(length(unique(b$subgroup[b$group == 1L])), 2L)
    expect_equal(length(unique(b$subgroup[b$group == 2L])), 1L)
})

test_that("constant numeric r, expression aesthetics, custom amount column, and sparse faceted long tables work", {
    ## Constant r = 0.35 + expression x + bg_circle_radius + donut_radius + label_radius
    d_expr <- data.frame(lon = c(1, 3), lat = c(2, 2), tot = c(16, 36), A = c(10, 12), B = c(6, 24))
    p_const_r <- ggplot() +
        geom_scatterpie(aes(x = lon * 2, y = lat, r = 0.35), data = d_expr,
                        cols = c("A", "B"), donut_radius = 0.4,
                        bg_circle_radius = 1.2, label_radius = 1.1) +
        coord_fixed()
    expect_silent(b_const <- ggplot_build(p_const_r))
    expect_equal(nrow(b_const$data[[3]]), 4L)

    p_expr_r <- ggplot() +
        geom_scatterpie(aes(x = lon, y = lat, r = sqrt(tot) / 10), data = d_expr,
                        cols = c("A", "B"), sorted_by_radius = TRUE,
                        bg_circle_radius = 1.15, label_radius = 1.05) +
        coord_fixed()
    expect_silent(b_expr <- ggplot_build(p_expr_r))
    expect_equal(length(unique(b_expr$data[[2]]$group)), 4L)

    ## Custom `amount` aesthetic with `label_show_ratio = FALSE` + extra slice-level column `se`
    d_long_amt <- data.frame(
        x = rep(c(1, 4), each = 2),
        y = rep(1, 4),
        r = rep(0.5, 4),
        cat = c("A", "B", "A", "B"),
        count = c(15, 35, 40, 10),
        se = c(0.11, 0.22, 0.33, 0.44),
        row_uid = 1:4
    )
    p_amt <- ggplot() +
        geom_scatterpie(aes(x = x, y = y, r = r, amount = count),
                        data = d_long_amt, cols = "cat", long_format = TRUE,
                        label_radius = 1.1, label_show_ratio = FALSE) +
        coord_fixed()
    expect_silent(b_amt <- ggplot_build(p_amt))
    expect_equal(sort(as.numeric(b_amt$data[[2]]$label)), c(10, 15, 35, 40))

    ## Sparse long-format co-located pies separated across facets re-normalize to 2*pi per panel
    d_sparse_fac <- data.frame(
        organ = c("Brain", "Liver"),
        x = c(1, 1),
        y = c(1, 1),
        r = c(0.5, 0.5),
        cat = c("A", "C"),
        value = c(30, 60)
    )
    p_sf <- ggplot(d_sparse_fac) +
        geom_scatterpie(aes(x = x, y = y, r = r), data = d_sparse_fac,
                        cols = "cat", long_format = TRUE) +
        facet_wrap(~ organ) +
        coord_fixed()
    b_sf <- ggplot_build(p_sf)$data[[1]]
    for (pnl in unique(b_sf$PANEL)) {
        sub <- b_sf[b_sf$PANEL == pnl, ]
        expect_equal(poly_area(sub$x, sub$y), pi * 0.5^2, tolerance = 1e-2)
    }

    ## Multi-pie long_format keeps every pie's [.start, .end] strictly in [0, 2*pi]
    ## so right-half slice labels never flip `hjust` due to cumulative-offset shifts
    d_4pies <- rbind(
        data.frame(x = 1, y = 1, r = 0.4, cell = c("A", "B", "C"), value = c(0.65, 0.35, 0.00)),
        data.frame(x = 1, y = 1, r = 0.2, cell = c("A", "B", "C"), value = c(0.00, 0.20, 0.80)),
        data.frame(x = 3, y = 1, r = 0.4, cell = c("A", "B", "C"), value = c(1.00, 0.00, 0.00)),
        data.frame(x = 5, y = 1, r = 0.4, cell = c("A", "B", "C"), value = c(0.45, 0.35, 0.20))
    )
    p_4 <- ggplot() +
        geom_scatterpie(aes(x = x, y = y, r = r), data = d_4pies, cols = "cell",
                        long_format = TRUE, label_radius = 1.2)
    ly_d <- p_4$layers[[1]]$data
    expect_true(all(ly_d$.start >= -1e-12 & ly_d$.end <= 2 * pi + 1e-12))
    ## Right-half 0.45 slice on 4th pie (x = 5) has mid_angle = 0.45*pi < pi => hjust == 0
    lab_d <- p_4$layers[[2]]$data
    expect_equal(lab_d$hjust[lab_d$x > 5 & lab_d$.RATIO == 0.45], 0)
})
