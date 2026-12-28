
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


##' @importFrom ggplot2 Stat GeomPolygon ggproto layer aes geom_text
GeomScatterpie <- ggproto("GeomScatterpie", GeomPolygon,
    default_aes = modifyList(
        GeomPolygon$default_aes,
        aes(colour = "black", linewidth = 0.5)
    )
)


##' Vectorized per-pie arc polygon Stat (#36, #44)
##'
##' Computes arc polygon vertices for all slices in a panel in a single
##' low-allocation vectorized pass without `ggforce::StatPie`'s `(x0, y0)`
##' grouping (which merged co-located samples into multi-slice Franken-pies) or
##' `arcPaths()`'s per-slice `vec_rbind()` loop. Full 2*pi solid circles omit
##' the `(x0, y0)` center return vertex, and full 2*pi donuts emit separate
##' outer/inner `subgroup` rings so neither solid nor donut 100% single-group
##' pies exhibit a 12-o'clock radial border slit.
##' @noRd
StatScatterpie <- ggproto("StatScatterpie", Stat,
    required_aes = c("x0", "y0", "r0", "r", "start", "end"),
    optional_aes = c("explode", "amount", "pie_id"),

    compute_panel = function(data, scales, n = 360, sep = 0) {
        if (is.null(data) || nrow(data) == 0L) {
            return(data)
        }
        ## If faceting (`facet_wrap` / `facet_grid`) split a sparse long-format
        ## co-located pie group across panels, re-normalize each pie to [0, 2*pi]
        ## within this panel using `amount`.
        if ("pie_id" %in% names(data) && "amount" %in% names(data)) {
            pid <- data$pie_id
            amt <- as.numeric(data$amount)
            amt[!is.finite(amt) | amt < 0] <- 0
            span_raw <- abs(data$end - data$start)
            pie_spans <- rowsum(span_raw, pid, reorder = FALSE)[, 1L]
            if (any(abs(pie_spans - 2 * pi) > 1e-4)) {
                ord_p <- order(pid)
                pid_s <- pid[ord_p]
                amt_s <- amt[ord_p]
                tots <- rowsum(amt_s, pid_s, reorder = FALSE)[, 1L]
                tot_row <- tots[match(pid_s, unique(pid_s))]
                p_st <- c(1L, which(pid_s[-1L] != pid_s[-length(pid_s)]) + 1L)
                p_ln <- diff(c(p_st, length(pid_s) + 1L))
                cs <- cumsum(amt_s)
                base_b <- c(0, cs[p_st[-1L] - 1L])
                loc_cs <- cs - rep.int(base_b, p_ln)
                denom <- ifelse(tot_row > 0, tot_row, 1)
                data$start[ord_p] <- ((loc_cs - amt_s) / denom) * (2 * pi)
                data$end[ord_p] <- (loc_cs / denom) * (2 * pi)
            }
        }

        span <- abs(data$end - data$start)
        keep <- is.finite(span) & span > 1e-12 &
            is.finite(data$x0) & is.finite(data$y0) &
            is.finite(data$r) & data$r > 0
        if (!all(keep)) {
            data <- data[keep, , drop = FALSE]
            span <- span[keep]
        }
        m <- nrow(data)
        if (m == 0L) {
            return(data[0L, , drop = FALSE])
        }

        n_arc <- pmax(3L, as.integer(ceiling(n / (2 * pi) * span)))
        r0 <- data$r0
        r0[is.na(r0)] <- 0
        is_donut <- r0 != 0
        is_full <- span >= (2 * pi - 1e-6)
        step_ang <- (data$end - data$start) / (n_arc - 1L)
        subgroup_vec <- NULL

        if (!any(is_donut)) {
            ## Fast lean path for solid / multi-slice pies (minimal transient vectors)
            need_center <- !is_full
            n_verts <- n_arc + as.integer(need_center)
            total_v <- sum(n_verts)

            slice_id <- rep.int(seq_len(m), n_verts)
            k0 <- sequence(n_verts, from = 0L)
            theta <- data$start[slice_id] + k0 * step_ang[slice_id]
            rad <- data$r[slice_id]
            if (any(need_center)) {
                center_idx <- cumsum(n_verts)[need_center]
                rad[center_idx] <- 0
            }
            vx <- data$x0[slice_id] + rad * sin(theta)
            vy <- data$y0[slice_id] + rad * cos(theta)
        } else {
            ## Donut / mixed path
            is_full_solid <- !is_donut & is_full
            is_full_donut <- is_donut & is_full
            n_verts <- ifelse(is_donut, 2L * n_arc,
                              ifelse(is_full_solid, n_arc, n_arc + 1L))
            total_v <- sum(n_verts)

            slice_id <- rep.int(seq_len(m), n_verts)
            local_k <- sequence(n_verts)
            na_rep <- n_arc[slice_id]
            is_outer <- local_k <= na_rep
            donut_rep <- is_donut[slice_id]
            is_inner_arc <- donut_rep & !is_outer
            is_center_pt <- !donut_rep & !is_full_solid[slice_id] & !is_outer

            k_eff <- local_k - 1L
            if (any(is_inner_arc)) {
                k_eff[is_inner_arc] <- 2L * na_rep[is_inner_arc] - local_k[is_inner_arc]
            }
            theta <- data$start[slice_id] + k_eff * step_ang[slice_id]
            rad <- data$r[slice_id]
            if (any(is_inner_arc)) {
                rad[is_inner_arc] <- r0[slice_id[is_inner_arc]]
            }
            if (any(is_center_pt)) {
                rad[is_center_pt] <- 0
            }
            vx <- data$x0[slice_id] + rad * sin(theta)
            vy <- data$y0[slice_id] + rad * cos(theta)

            ## Emit distinct outer/inner subgroups when full 2*pi donuts exist so
            ## grid::pathGrob draws a seamless annulus with no 12-o'clock radial slit.
            if (any(is_full_donut)) {
                subgroup_vec <- 2L * slice_id - 1L +
                    as.integer(is_inner_arc & is_full_donut[slice_id])
            }
        }

        if ("explode" %in% names(data)) {
            ex <- data$explode
            ex[is.na(ex)] <- 0
            if (any(ex != 0)) {
                mid_a <- 0.5 * (data$start + data$end)
                vx <- vx + (ex * sin(mid_a))[slice_id]
                vy <- vy + (ex * cos(mid_a))[slice_id]
            }
        }

        extra_cols <- setdiff(
            names(data),
            c("x0", "y0", "r0", "r", "start", "end", "group", "explode", "amount", "pie_id")
        )
        base_nms <- if (is.null(subgroup_vec)) c("x", "y", "group") else c("x", "y", "group", "subgroup")
        out <- vector("list", length(base_nms) + length(extra_cols))
        names(out) <- c(base_nms, extra_cols)
        out[["x"]] <- vx
        out[["y"]] <- vy
        ## Sequential integer group preserves exact row draw order
        out[["group"]] <- slice_id
        if (!is.null(subgroup_vec)) {
            out[["subgroup"]] <- subgroup_vec
        }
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

    ## Fall back to ggforce::geom_arc_bar only when GeomShape-specific offset/rounding
    ## params (`expand`, `radius`) are requested; otherwise use GeomScatterpie (GeomPolygon)
    ## for 1.6x faster rendering, zero `size` deprecation warnings, and seamless 2*pi donuts.
    if (any(c("expand", "radius") %in% names(params))) {
        params$data <- data
        params$mapping <- mapping
        params$stat <- StatScatterpie
        params$inherit.aes <- FALSE
        return(do.call(geom_arc_bar, params))
    }

    if ("size" %in% names(params) && !"linewidth" %in% names(params)) {
        params$linewidth <- params$size
        params$size <- NULL
    }
    layer_args <- list(
        geom = GeomScatterpie,
        stat = StatScatterpie,
        data = data,
        mapping = mapping,
        position = "identity",
        inherit.aes = FALSE
    )
    for (arg_nm in c("show.legend", "check.aes", "check.param", "key_glyph")) {
        if (arg_nm %in% names(params)) {
            layer_args[[arg_nm]] <- params[[arg_nm]]
            params[[arg_nm]] <- NULL
        }
    }
    if (!"na.rm" %in% names(params)) {
        params$na.rm <- FALSE
    }
    layer_args$params <- params
    do.call(layer, layer_args)
}


.add_circle_layer <- function(data, mapping, rvar, bg_circle_radius, ...) {
    mapping.circle <- mapping[names(mapping) %in% c("x0", "y0", "r", "color", "colour")]
    dt <- .extract_mapping_df(
        data, mapping,
        extract_aes = c("x0", "y0", "color", "colour"),
        col_var = rvar
    )
    dt[[rvar]] <- dt[[rvar]] * bg_circle_radius
    dt[[".c_start"]] <- rep.int(0, nrow(dt))
    dt[[".c_end"]] <- rep.int(2 * pi, nrow(dt))
    dt[[".c_id"]] <- seq_len(nrow(dt))
    mapping.circle <- modifyList(
        mapping.circle,
        aes(r0 = 0, start = !!sym(".c_start"), end = !!sym(".c_end"), group = !!sym(".c_id"))
    )
    dot_params <- list(...)
    dot_params <- dot_params[!names(dot_params) %in% c("fontsize", "fontface", "fontfamily")]
    dot_params <- .check_aes_in_params(dot_params, c("color", "colour"))
    do.call(.build_pie_layer, c(list(data = dt, mapping = mapping.circle, fill = "white"), dot_params))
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
    cols_keep <- intersect(extract.var, colnames(data))
    ## Deduplicate per pie (`.pie.id`) when available so co-located pies keep their own circles
    if (".pie.id" %in% colnames(data)) {
        first_rows <- !duplicated(data[[".pie.id"]])
        return(data[first_rows, cols_keep, drop = FALSE])
    }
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
.set_lab_mapping <- function(mapping, label_radius, label_show_ratio,
                             bg_circle_radius, amount_var = "value") {
    lab.default <- aes(x = !!sym("x"), y = !!sym("y"), hjust = !!sym("hjust"), vjust = !!sym("vjust"))
    lab.mapping <- NULL
    if (!is.null(label_radius)) {
        if (!label_show_ratio) {
            lab.mapping <- aes(label = !!sym(amount_var))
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
    val <- get_aes_var(mapping, "amount")
    res1 <- .set_lab_mapping(
        mapping, label_radius, label_show_ratio,
        bg_circle_radius, amount_var = val
    )
    if (is.null(res1$mapping)) {
        return(pie)
    }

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
