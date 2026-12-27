
round_digit <- function(d) {
    if (d > 1) {
        round(d)
    } else if (d == 0) {
        0
    } else {
        round(d, -as.integer(floor(log10(abs(d)))))
    }
}


is_fixed_radius <- function(rvar) {
    x <- suppressWarnings(as.numeric(rvar))
    if (is.na(x)) {
        return(FALSE)
    }
    return(TRUE)
}


##' Vectorized per-pie arc polygon Stat (#36, #44)
##'
##' Computes arc polygon vertices for all slices in a panel in a single
##' vectorized pass without `ggforce::StatPie`'s `(x0, y0)` grouping (which
##' merged co-located samples into multi-slice Franken-pies) or `arcPaths()`'s
##' per-slice `vec_rbind()` loop, and omits the `(x0, y0)` center-seam vertex
##' on full 2*pi solid circles (`r0 == 0`).
##' @noRd
StatScatterpie <- ggproto("StatScatterpie", Stat,
    required_aes = c("x0", "y0", "r0", "r", "start", "end"),
    optional_aes = c("explode", "amount"),

    compute_panel = function(data, scales, n = 360, sep = 0) {
        if (is.null(data) || nrow(data) == 0L) {
            return(data)
        }
        span <- abs(data$end - data$start)
        keep <- is.finite(span) & span > 1e-12 &
            is.finite(data$x0) & is.finite(data$y0) &
            is.finite(data$r) & data$r > 0
        data <- data[keep, , drop = FALSE]
        m <- nrow(data)
        if (m == 0L) {
            return(data[0L, , drop = FALSE])
        }

        span <- abs(data$end - data$start)
        n_arc <- pmax(3L, as.integer(ceiling(n / (2 * pi) * span)))
        r0 <- data$r0
        r0[is.na(r0)] <- 0
        is_donut <- r0 != 0
        ## Solid full-circle pies (2*pi, r0 == 0) need no center return vertex,
        ## avoiding the 12-o'clock radial border slit on 100% single-group pies.
        is_full_solid <- !is_donut & (span >= (2 * pi - 1e-6))

        n_verts <- ifelse(is_donut, 2L * n_arc,
                          ifelse(is_full_solid, n_arc, n_arc + 1L))
        total_v <- sum(n_verts)

        slice_id <- rep.int(seq_len(m), n_verts)
        local_k <- sequence(n_verts) # 1 .. n_verts[i] per slice
        na_rep <- n_arc[slice_id]
        donut_rep <- is_donut[slice_id]
        full_rep <- is_full_solid[slice_id]

        is_outer <- local_k <= na_rep
        is_inner_arc <- donut_rep & !is_outer
        is_center_pt <- !donut_rep & !full_rep & !is_outer

        ## Normalized parameter t in [0, 1] along each arc
        t_param <- numeric(total_v)
        ## Outer arc: k = 1..n_arc => (k - 1) / (n_arc - 1)
        t_param[is_outer] <- (local_k[is_outer] - 1) / (na_rep[is_outer] - 1)
        ## Inner donut arc (reversed): k = n_arc+1 .. 2*n_arc => (2*n_arc - k) / (n_arc - 1)
        if (any(is_inner_arc)) {
            t_param[is_inner_arc] <- (2 * na_rep[is_inner_arc] - local_k[is_inner_arc]) /
                (na_rep[is_inner_arc] - 1)
        }

        st_rep <- data$start[slice_id]
        en_rep <- data$end[slice_id]
        theta <- st_rep + (en_rep - st_rep) * t_param

        rad <- data$r[slice_id]
        if (any(is_inner_arc)) {
            rad[is_inner_arc] <- r0[slice_id[is_inner_arc]]
        }
        if (any(is_center_pt)) {
            rad[is_center_pt] <- 0
            theta[is_center_pt] <- st_rep[is_center_pt]
        }

        vx <- data$x0[slice_id] + rad * sin(theta)
        vy <- data$y0[slice_id] + rad * cos(theta)

        if ("explode" %in% names(data)) {
            ex <- data$explode
            ex[is.na(ex)] <- 0
            if (any(ex != 0)) {
                mid_a <- 0.5 * (data$start + data$end)
                ox <- ex * sin(mid_a)
                oy <- ex * cos(mid_a)
                vx <- vx + ox[slice_id]
                vy <- vy + oy[slice_id]
            }
        }

        extra_cols <- setdiff(names(data), c("x0", "y0", "r0", "r", "start", "end", "group", "explode"))
        out <- vector("list", length(extra_cols) + 4L)
        names(out) <- c("x", "y", "group", "index", extra_cols)
        out[["x"]] <- vx
        out[["y"]] <- vy
        ## Sequential integer group preserves exact row draw order in GeomArcBar
        out[["group"]] <- slice_id
        out[["index"]] <- (local_k - 1) / pmax(1L, n_verts[slice_id] - 1L)
        for (col in extra_cols) {
            out[[col]] <- data[[col]][slice_id]
        }

        structure(out, class = "data.frame", row.names = .set_row_names(total_v))
    }
)


.build_pie_layer <- function(data, mapping, ...) {
    params <- list(...)
    if ("label" %in% names(mapping)) {
        mapping[["label"]] <- NULL
    }
    params <- params[!names(params) %in% c("fontsize", "fontface", "fontfamily")]
    params$data <- data
    params$mapping <- mapping
    params$stat <- StatScatterpie
    params$inherit.aes <- FALSE
    do.call(geom_arc_bar, params)
}


.add_circle_layer <- function(data, mapping, rvar, bg_circle_radius, ...) {
    mapping.circle <- mapping[names(mapping) %in% c("x0", "y0", "r", "color", "colour")]
    dt <- .extract_mapping_df(
        data, mapping,
        extract_aes = c("x0", "y0", "color", "colour"),
        col_var = rvar
    )
    dt[[rvar]] <- dt[[rvar]] * bg_circle_radius
    dot_params <- list(...)
    dot_params <- dot_params[!names(dot_params) %in% c("fontsize", "fontface", "fontfamily")]
    params <- c(
        list(data = dt, mapping = mapping.circle, inherit.aes = FALSE, fill = "white"),
        dot_params
    )
    params <- .check_aes_in_params(params, c("color", "colour"))
    do.call(geom_circle, params)
}


.check_donut_radius <- function(x) {
    if (x > 1 || x < 0) {
        warning("The `donut_radius` should be in range [0, 1]; set to 0.5 automatically.",
                call. = FALSE)
        x <- 0.5
    }
    return(x)
}


.extract_mapping_df <- function(data,
                                mapping,
                                extract_aes = c("x0", "y0"),
                                col_var = NULL) {
    extract.var <- unlist(lapply(extract_aes, function(x) get_aes_var(mapping, x)))
    extract.var <- union(col_var, extract.var)
    ## Deduplicate per pie (`.pie.id`) when available so co-located pies keep their own circles
    if (".pie.id" %in% colnames(data)) {
        first_rows <- !duplicated(data[[".pie.id"]])
        return(data[first_rows, colnames(data) %in% extract.var, drop = FALSE])
    }
    cols_keep <- intersect(extract.var, colnames(data))
    df <- data[, cols_keep, drop = FALSE]
    df[!duplicated(df), , drop = FALSE]
}


.check_aes_in_params <- function(params, aes_var) {
    for (i in aes_var) {
        if (i %in% names(params)) {
            params[[i]] <- NULL
        }
    }
    return(params)
}


#' @importFrom rlang sym
.set_lab_mapping <- function(mapping, label_radius, label_show_ratio, bg_circle_radius) {
    lab.default <- aes(x = !!sym("x"), y = !!sym("y"), hjust = !!sym("hjust"), vjust = !!sym("vjust"))
    lab.mapping <- NULL
    if (!is.null(label_radius)) {
        if (!label_show_ratio) {
            lab.mapping <- aes(label = !!sym("value"))
        } else {
            lab.mapping <- aes(label = !!sym(".RATIO"))
        }
        lab.mapping <- modifyList(lab.default, lab.mapping)
    }

    if ("label" %in% names(mapping)) {
        if (is.null(label_radius)) label_radius <- 1.06
        lab.mapping <- mapping["label"]
        lab.mapping <- modifyList(lab.default, lab.mapping)
    }

    if (any(c("color", "colour") %in% names(mapping)) && is.null(bg_circle_radius) && !is.null(lab.mapping)) {
        lab.mapping <- modifyList(lab.mapping, mapping["color"] %|aes|% mapping["colour"])
    }
    return(list(mapping = lab.mapping, rlabel = label_radius))
}


.add_label_layer <- function(pie, data, mapping, label_radius,
                             label_show_ratio, label_threshold,
                             bg_circle_radius, ...) {
    res1 <- .set_lab_mapping(mapping, label_radius, label_show_ratio, bg_circle_radius)
    if (is.null(res1$mapping)) {
        return(pie)
    }

    val <- get_aes_var(mapping, "amount")
    r.aes <- get_aes_var(mapping, "r")
    x.aes <- get_aes_var(mapping, "x0")
    y.aes <- get_aes_var(mapping, "y0")

    ## Vectorized label coordinates directly from precomputed per-pie .start/.end/.ratio
    mid_angle <- 0.5 * (data[[".start"]] + data[[".end"]])
    ratio_round <- round(data[[".ratio"]], 2)
    val_round <- round(data[[val]], 2)
    below <- is.na(ratio_round) | (ratio_round < label_threshold)
    ratio_round[below] <- NA_real_
    val_round[below] <- NA_real_

    lab_df <- data
    lab_df[[".RATIO"]] <- ratio_round
    lab_df[[val]] <- val_round
    lab_df[["hjust"]] <- ifelse(mid_angle > pi, 1, 0)
    lab_df[["vjust"]] <- ifelse(mid_angle < pi / 2 | mid_angle > 3 * pi / 2, 0, 1)
    lab_df[["x"]] <- res1$rlabel * data[[r.aes]] * sin(mid_angle) + data[[x.aes]]
    lab_df[["y"]] <- res1$rlabel * data[[r.aes]] * cos(mid_angle) + data[[y.aes]]

    params <- list(
        data = lab_df,
        mapping = res1$mapping,
        inherit.aes = FALSE
    )
    if (!is.null(bg_circle_radius)) {
        params$show.legend <- FALSE
    }
    dot.params <- .extract_label_dot_params(list(...))
    text.layer <- do.call("geom_text", c(params, dot.params))
    return(list(pie, text.layer))
}


`%|aes|%` <- function(a, b) {
    if (!is.null(a[[1]]))
        a
    else b
}


.extract_label_dot_params <- function(x) {
    nm1 <- c("size", "family", "fontface")
    nm2 <- c("fontsize", "fontfamily", "fontface")
    indx <- match(nm2, names(x))
    indx <- indx[!is.na(indx)]
    if (length(indx) == 0) {
        return(NULL)
    }
    x <- x[indx]
    indx <- match(names(x), nm2)
    names(x) <- nm1[indx]
    return(x)
}
