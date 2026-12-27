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
