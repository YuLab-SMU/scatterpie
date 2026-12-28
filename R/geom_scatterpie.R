##' scatter pie plot
##'
##'
##' @title geom_scatterpie
##' @rdname geom-scatterpie
##' @param mapping aes mapping
##' @param data data
##' @param cols cols the pie data
##' @param pie_scale amount to scale the pie size if there is no radius mapping exists
##' @param sorted_by_radius whether plotting large pie first
##' @param legend_name name of fill legend
##' @param long_format logical whether use long format of input data
##' @param label_radius numeric the radius of label position (relative the radius of pie),
##' default is NULL, when it is provided, the ratio or value label will be displayed.
##' @param label_show_ratio logical only work when \code{label_radius} is not NULL,
##' default is TRUE, meaning the ratio of label will be displayed.
##' @param label_threshold numeric the threshold is to control display the label, the ratio of 
##' slice pie smaller than the threshold will not be displayed. default is 0.
##' @param donut_radius numeric the radius of donut chart (relative the radius of circle), default is NULL.
##' it should be between 0 and 1, if it is provided, the donut chart will be displayed instead of pie chart.
##' @param bg_circle_radius numeric the radius of background circle, default is FALSE, we suggest setting it 
##' to between 1 and 1.5 .
##' @param ... additional parameters
##' @importFrom ggforce geom_arc_bar geom_circle
##' @importFrom utils modifyList
##' @importFrom tidyr gather
##' @importFrom rlang enquo
##' @importFrom rlang !!
##' @importFrom ggplot2 aes_ aes
##' @importFrom ggfun get_aes_var
##' @importFrom stats as.formula
##' @importFrom dplyr bind_rows group_by group_split
##' @export
##' @return layer
##' @author Guangchuang Yu
##' @examples
##' library(ggplot2)
##' d <- data.frame(x=rnorm(5), y=rnorm(5))
##' d$A <- abs(rnorm(5, sd=1))
##' d$B <- abs(rnorm(5, sd=2))
##' d$C <- abs(rnorm(5, sd=3))
##' 
##' ggplot() + 
##' geom_scatterpie(
##'   aes(x=x, y=y), data=d, cols=c("A", "B", "C")
##' ) + 
##' coord_fixed()
##' 
##' ggplot() + 
##' geom_scatterpie(
##'   aes(x=x, y=y), data = d, cols=c("A", "B", "C"), 
##'   label_radius=1.05
##' ) + 
##' coord_fixed()
##'
##' d <- tidyr::gather(d, key="letters", value="value", -x:-y)
##' ggplot() + geom_scatterpie(aes(x=x, y=y), data=d, cols="letters", long_format=TRUE) + coord_fixed()
##' p1 <- ggplot() + 
##'       geom_scatterpie(
##'         mapping = aes(x=x, y=y), data=d, cols="letters", 
##'         long_format=TRUE, 
##'         donut_radius=.5
##'       ) + 
##'       coord_fixed()
##' p1
##' p2 <- ggplot() + 
##'       geom_scatterpie(
##'         mapping = aes(x=x, y=y), data=d, cols="letters", 
##'         long_format=TRUE, 
##'         donut_radius = .5, 
##'         bg_circle_radius = 1.2
##'       ) + 
##'       coord_fixed()
##' p2
##' d |> dplyr::select(c(x, y)) |> dplyr::distinct() |> dplyr::mutate(Cell=c('A','A','B','C','B')) -> d2
##' d |> dplyr::left_join(d2) -> d3
##' d3$r_size <- c(2, 3, 4, 5, 6) * .01
##' 
##' head(d3)
##' p3 <- ggplot() +
##'      geom_scatterpie(data = d3, mapping = aes(x=x, y=y, r = r_size, color=Cell), cols="letters",
##'                      long_format=TRUE, donut_radius=.5, color = NA, linewidth=2,
##'                       bg_circle_radius=1.2) + coord_fixed()
##' p3
##'
##' p4 <- ggplot() +
##'       geom_scatterpie(data = d3,
##'                       mapping = aes(x, y = y, r = r_size),
##'                       cols = 'letters',
##'                       long_format = TRUE,
##'                       label_radius = 1.1,
##'                       label_show_ratio = FALSE,
##'                       label_threshold = 0.06,
##'                       fontsize = 3
##'       ) +
##'       coord_fixed()
##' p4
geom_scatterpie <- function(mapping = NULL, data = NULL, cols, pie_scale = 1, 
                            sorted_by_radius = FALSE, legend_name = "type", 
                            long_format = FALSE, label_radius = NULL, 
                            label_show_ratio = TRUE, label_threshold = 0,
                            donut_radius = NULL, bg_circle_radius = NULL, ...) {

    structure(list(
        mapping = mapping,
        data = data,
        cols = cols,
        pie_scale = pie_scale,
        sorted_by_radius = sorted_by_radius,
        legend_name = legend_name,
        long_format = long_format,
        label_radius = label_radius,
        label_show_ratio = label_show_ratio,
        label_threshold = label_threshold,
        donut_radius = donut_radius,
        bg_circle_radius = bg_circle_radius,
        ...
        ),
        class = "layer_scatterpie"
    )                            
}


##' @importFrom rlang sym eval_tidy
##' @rdname geom-scatterpie
##' @export
geom_scatterpie2 <- function(mapping = NULL, data, cols, pie_scale = 1, 
                            sorted_by_radius = FALSE, legend_name = "type", 
                            long_format = FALSE, label_radius = NULL, 
                            label_show_ratio = TRUE, label_threshold = 0,
                            donut_radius = NULL, bg_circle_radius = NULL, ...){
    if (is.null(mapping))
        mapping <- aes(x = !!sym("x"), y = !!sym("y"))

    if (is.null(data) || !is.data.frame(data)) {
        stop("`data` must be a non-NULL data.frame.", call. = FALSE)
    }
    data <- as.data.frame(data)
    n_in <- nrow(data)

    ## Resolve plain column, numeric constant (e.g. aes(r = 0.2)), or expression
    ## aesthetics (e.g. aes(r = sqrt(total)/10), aes(x = lon * 2)) uniformly so
    ## donut_radius, bg_circle_radius, label_radius, and sorted_by_radius never fail.
    materialize_num_aes <- function(dat, map, aes_nm, fallback_col) {
        if (!aes_nm %in% names(map)) {
            stop("Required aesthetic `", aes_nm, "` is missing.", call. = FALSE)
        }
        vnm <- get_aes_var(map, aes_nm)
        if (length(vnm) == 1L && !is.na(vnm) && vnm %in% names(dat)) {
            return(list(data = dat, mapping = map, var = vnm))
        }
        val <- tryCatch(eval_tidy(map[[aes_nm]], data = dat), error = function(e) NULL)
        if (is.null(val) || !is.numeric(val) || !(length(val) %in% c(1L, nrow(dat)))) {
            stop("Mapped `", aes_nm, "` (", vnm, ") could not be evaluated in `data`.",
                 call. = FALSE)
        }
        dat[[fallback_col]] <- if (length(val) == 1L) rep.int(as.numeric(val), nrow(dat)) else as.numeric(val)
        new_aes <- aes(tmp = !!sym(fallback_col))
        names(new_aes) <- aes_nm
        map <- modifyList(map, new_aes)
        list(data = dat, mapping = map, var = fallback_col)
    }

    mx <- materialize_num_aes(data, mapping, "x", ".X0")
    data <- mx$data; mapping <- mx$mapping; xvar <- mx$var
    my <- materialize_num_aes(data, mapping, "y", ".Y0")
    data <- my$data; mapping <- my$mapping; yvar <- my$var

    has_r_aes <- "r" %in% names(mapping)
    if (!has_r_aes) {
        xrng <- range(data[[xvar]], na.rm = TRUE)
        size <- diff(xrng) / 50 * pie_scale
        if (!is.finite(size) || size <= 0) size <- 0.5 * pie_scale
        rvar <- if ("r" %in% names(data) && !("r" %in% cols)) ".R" else "r"
        data[[rvar]] <- rep.int(size, n_in)
        mapping <- modifyList(mapping, aes(r = !!sym(rvar)))
    } else {
        mr <- materialize_num_aes(data, mapping, "r", ".R")
        data <- mr$data; mapping <- mr$mapping; rvar <- mr$var
    }

    if (!is.null(donut_radius)) {
        donut_radius <- .check_donut_radius(donut_radius)
        data$.R0 <- data[[rvar]] * donut_radius
        r0_aes <- aes(r0 = !!sym(".R0"))
    } else {
        r0_aes <- aes(r0 = 0)
    }

    amount_var <- "value"
    if ("amount" %in% names(mapping)) {
        cand_amt <- get_aes_var(mapping, "amount")
        if (length(cand_amt) == 1L && cand_amt %in% names(data)) {
            amount_var <- cand_amt
        } else if (isTRUE(long_format)) {
            ma <- materialize_num_aes(data, mapping, "amount", ".AMOUNT")
            data <- ma$data; mapping <- ma$mapping; amount_var <- ma$var
        }
    }

    if (isTRUE(long_format)) {
        if (length(cols) != 1L || !cols %in% names(data)) {
            stop("When `long_format = TRUE`, `cols` must name the category column in `data`.",
                 call. = FALSE)
        }
        if (!amount_var %in% names(data)) {
            stop("When `long_format = TRUE`, `data` must contain amount column `", amount_var, "`.",
                 call. = FALSE)
        }
        df_raw <- data
        if (cols != legend_name) {
            names(df_raw)[names(df_raw) == cols] <- legend_name
        }

        ## Identify distinct pies:
        ## - Honor explicit `group` aesthetic if supplied;
        ## - Otherwise group by `(x, y, r)` (never splitting on extra slice-level
        ##   columns such as `se` or `row_id`) plus per-category occurrence index
        ##   (exact for gather / pivot_longer / complete rbind) or sequential
        ##   cycle-splitting when category counts are unequal (sparse rbind).
        ## - `StatScatterpie$compute_panel` also receives `pie_id` so any co-located
        ##   sparse pies separated later by `facet_wrap` / `facet_grid` automatically
        ##   re-normalize to `[0, 2*pi]` within each panel.
        if ("group" %in% names(mapping)) {
            gvar <- get_aes_var(mapping, "group")
            gval <- if (gvar %in% names(df_raw)) df_raw[[gvar]] else eval_tidy(mapping[["group"]], df_raw)
            pie_key <- as.character(gval)
        } else {
            base_loc <- paste(df_raw[[xvar]], df_raw[[yvar]], df_raw[[rvar]], sep = "\r")
            cat_chr <- as.character(df_raw[[legend_name]])
            loc_cat <- paste(base_loc, cat_chr, sep = "\r")
            if (!anyDuplicated(loc_cat)) {
                pie_key <- base_loc
            } else {
                n_raw <- length(loc_cat)
                ord_lc <- order(loc_cat)
                sorted_lc <- loc_cat[ord_lc]
                run_starts <- c(1L, which(sorted_lc[-1L] != sorted_lc[-n_raw]) + 1L)
                run_lens <- diff(c(run_starts, n_raw + 1L))
                occ <- integer(n_raw)
                occ[ord_lc] <- sequence(run_lens)

                ## Check if every (base_loc) has balanced category counts (gather / complete rbind)
                ## or unbalanced sparse rbind blocks where 0-value rows were pre-filtered
                base_id <- match(base_loc, unique(base_loc))
                max_occ_by_base <- tapply(occ, base_id, max)
                cnt_by_base <- tabulate(base_id)
                n_cat_by_base <- tapply(cat_chr, base_id, function(z) length(unique(z)))
                unbalanced_bases <- which(
                    max_occ_by_base > 1L &
                    (cnt_by_base != as.integer(max_occ_by_base) * as.integer(n_cat_by_base))
                )
                if (length(unbalanced_bases) > 0L) {
                    for (ub in unbalanced_bases) {
                        idxs <- which(base_id == ub)
                        seen <- character()
                        cyc <- 1L
                        for (ii in idxs) {
                            cc <- cat_chr[ii]
                            if (cc %in% seen) {
                                cyc <- cyc + 1L
                                seen <- cc
                            } else {
                                seen <- c(seen, cc)
                            }
                            occ[ii] <- cyc
                        }
                    }
                }
                pie_key <- paste(base_loc, occ, sep = "\r")
            }
        }

        pie_id_raw <- match(pie_key, unique(pie_key))
        n_pies_raw <- if (length(pie_id_raw) > 0L) max(pie_id_raw) else 0L

        if (n_pies_raw > 0L && isTRUE(sorted_by_radius) && rvar %in% names(df_raw)) {
            first_idx <- match(seq_len(n_pies_raw), pie_id_raw)
            pie_r <- df_raw[[rvar]][first_idx]
            pie_rank <- order(pie_r, decreasing = TRUE)
            pie_id_raw <- match(pie_id_raw, pie_rank)
        }

        ## Order rows by pie_id while preserving within-pie category order
        ord_p <- order(pie_id_raw)
        df_ord <- df_raw[ord_p, , drop = FALSE]
        pid <- pie_id_raw[ord_p]

        amt <- as.numeric(df_ord[[amount_var]])
        amt[!is.finite(amt) | amt < 0] <- 0
        if (length(pid) == 0L) {
            df <- df_ord
            df[[".pie.id"]] <- integer()
            df[[".start"]] <- numeric()
            df[[".end"]] <- numeric()
            df[[".ratio"]] <- numeric()
        } else {
            pie_totals <- rowsum(amt, pid, reorder = FALSE)[, 1L]
            tot_per_row <- pie_totals[match(pid, unique(pid))]

            valid_row <- tot_per_row > 0 & amt > 0
            p_starts <- c(1L, which(pid[-1L] != pid[-length(pid)]) + 1L)
            p_lens <- diff(c(p_starts, length(pid) + 1L))
            cs_all <- cumsum(amt)
            base_before <- c(0, cs_all[p_starts[-1L] - 1L])
            local_cs <- cs_all - rep.int(base_before, p_lens)

            denom <- ifelse(tot_per_row > 0, tot_per_row, 1)
            end_ang <- (local_cs / denom) * (2 * pi)
            start_ang <- ((local_cs - amt) / denom) * (2 * pi)
            ratio_vec <- amt / denom

            df <- df_ord[valid_row, , drop = FALSE]
            df[[".pie.id"]] <- pid[valid_row]
            df[[".start"]] <- start_ang[valid_row]
            df[[".end"]] <- end_ang[valid_row]
            df[[".ratio"]] <- ratio_vec[valid_row]
            df[[amount_var]] <- amt[valid_row]
        }
    } else {
        if (!all(cols %in% names(data))) {
            missing_c <- setdiff(cols, names(data))
            stop("Columns not found in `data`: ", paste(missing_c, collapse = ", "), call. = FALSE)
        }
        mat <- as.matrix(data[, cols, drop = FALSE])
        storage.mode(mat) <- "double"
        mat[!is.finite(mat) | mat < 0] <- 0

        totals <- rowSums(mat)
        keep_pies <- totals > 0
        data <- data[keep_pies, , drop = FALSE]
        mat <- mat[keep_pies, , drop = FALSE]
        totals <- totals[keep_pies]

        n_pies <- nrow(data)
        if (n_pies > 0L && isTRUE(sorted_by_radius) && rvar %in% names(data)) {
            ord_r <- order(data[[rvar]], decreasing = TRUE)
            data <- data[ord_r, , drop = FALSE]
            mat <- mat[ord_r, , drop = FALSE]
            totals <- totals[ord_r]
        }

        k_cats <- length(cols)
        if (n_pies == 0L || k_cats == 0L) {
            meta_cols <- setdiff(names(data), cols)
            df <- data[0L, meta_cols, drop = FALSE]
            df[[legend_name]] <- factor(character(), levels = cols)
            df[[amount_var]] <- numeric()
            df[[".pie.id"]] <- integer()
            df[[".start"]] <- numeric()
            df[[".end"]] <- numeric()
            df[[".ratio"]] <- numeric()
        } else {
            ## Transpose to K x P so column-major flattening groups each pie's K slices contiguously
            t_mat <- t(mat)
            cum_mat <- t_mat
            if (k_cats > 1L) {
                for (k in 2L:k_cats) {
                    cum_mat[k, ] <- cum_mat[k - 1L, ] + t_mat[k, ]
                }
            }
            amt_flat <- as.vector(t_mat)
            cum_end_flat <- as.vector(cum_mat)
            cum_start_flat <- cum_end_flat - amt_flat
            tot_flat <- rep(totals, each = k_cats)

            pos_mask <- amt_flat > 0
            pie_idx <- rep(seq_len(n_pies), each = k_cats)[pos_mask]
            cat_idx <- rep.int(seq_len(k_cats), n_pies)[pos_mask]

            ratio_keep <- amt_flat[pos_mask] / tot_flat[pos_mask]
            start_keep <- (cum_start_flat[pos_mask] / tot_flat[pos_mask]) * (2 * pi)
            end_keep <- (cum_end_flat[pos_mask] / tot_flat[pos_mask]) * (2 * pi)

            meta_cols <- setdiff(names(data), cols)
            df <- data[pie_idx, meta_cols, drop = FALSE]
            rownames(df) <- NULL
            df[[legend_name]] <- factor(cols[cat_idx], levels = cols)
            df[[amount_var]] <- amt_flat[pos_mask]
            df[[".pie.id"]] <- pie_idx
            df[[".start"]] <- start_keep
            df[[".end"]] <- end_keep
            df[[".ratio"]] <- ratio_keep
        }
    }

    df[[".slice.id"]] <- seq_len(nrow(df))
    names(mapping)[match(c("x", "y"), names(mapping))] <- c("x0", "y0")
    mapping <- modifyList(
        mapping,
        c(r0_aes,
          aes(fill = !!sym(legend_name),
              amount = !!sym(amount_var),
              pie_id = !!sym(".pie.id"),
              start = !!sym(".start"),
              end = !!sym(".end"),
              group = !!sym(".slice.id")))
    )

    pie.layer <- .build_pie_layer(df, mapping, ...)
    if (!is.null(bg_circle_radius)) {
        circle.layer <- .add_circle_layer(
            data = df, mapping = mapping, rvar = rvar,
            bg_circle_radius = bg_circle_radius, ...
        )
        pie.layer <- list(circle.layer, pie.layer)
    }
    pie.layer <- .add_label_layer(
        pie.layer, df, mapping, label_radius,
        label_show_ratio, label_threshold,
        bg_circle_radius, ...
    )
    return(pie.layer)
}


##' @importFrom ggplot2 ggplot_add
##' @method ggplot_add layer_scatterpie
##' @export
ggplot_add.layer_scatterpie <- function(object, plot, object_name, ...) {
    if (is.null(object$data)) object$data <- plot$data
    layer <- do.call(geom_scatterpie2, object)
    ggplot_add(layer, plot, object_name, ...)
}

