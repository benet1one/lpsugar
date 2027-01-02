
# Class -----------------------

as_sparse <- function(x) {
    if (inherits(x, "lpsugar_sparse_matrix")) {
        return(x)
    }
    if (!inherits(x, "simple_triplet_matrix")) {
        x <- slam::as.simple_triplet_matrix(x)
    }
    
    class(x) <- c("lpsugar_sparse_matrix", class(x))
    return(x)
}

#' @export
print.lpsugar_sparse_matrix <- function(x, ...) {
    print(as.matrix(x))
    cat("with class 'lpsugar_sparse_matrix'\n")
    invisible(x)
}

#' @export
`[.lpsugar_sparse_matrix` <- function(x, i, j, drop = FALSE) {
    if (!isFALSE(drop)) {
        cli_abort("Internal error, drop = TRUE not available for sparse matrices")
    }
    
    if (!missing(i) && anyDuplicated(i)) {
        out <- lapply(i, \(r) x[r, ]) |> bind_simple_triplet_matrices()
        
        if (!missing(j)) {
            out <- out[, j]
        }
    } 
    else if (FALSE && is.integer(i) && missing(j) && nargs() == 3) {
        # x[i, ], but not x[i]
        i <- as.vector(i)
        
        if (is.unsorted(i)) {
            # TODO
            out <- NextMethod()
        }
        else {
            keep <- match(x$i, i, 0L) > 0L
            x$i <- x$i[keep]
            x$j <- x$j[keep]
            x$v <- x$v[keep]
            
            seq_rows <- seq_len(x$nrow)
            row_missing <- match(seq_rows, i, 0L) == 0L
            new_row <- seq_rows - cumsum(row_missing)
            
            x$i <- new_row[x$i]
            x$nrow <- length(i)
            
            out <- x
        }
    }
    else {
        out <- NextMethod()
    }
    
    as_sparse(out)
}
#' @export
`[<-.lpsugar_sparse_matrix` <- function(x, ..., value) {
    NextMethod() |> as_sparse()
}

# Operations ------------------

#' @export
`==.lpsugar_sparse_matrix` <- function(e1, e2) {
    if (slam::is.simple_triplet_matrix(e1)) {
        e1 <- as.matrix(e1)
    }
    if (slam::is.simple_triplet_matrix(e2)) {
        e2 <- as.matrix(e2)
    }
    
    e1 == e2
}

#' @export
Ops.lpsugar_sparse_matrix <- function(e1, e2) {
    if (missing(e2)) {
        out <- NextMethod() |> as_sparse()
        return(out)
    }
    
    op <- .Generic
    
    if (op == "-") {
        if (is_zero(e1)) {
            e2$v <- (-e2$v)
            return(e2)
        }
        if (is_zero(e2)) {
            return(e1)
        }
    }
    
    if (op == "+" || op == "-") {
        if (rlang::is_atomic(e1, n = 1)) {
            e1 <- array(e1, dim = dim(e2))
        }
        if (rlang::is_atomic(e2, n = 1)) {
            e2 <- array(e2, dim = dim(e1))
        }
    }
    
    NextMethod() |> as_sparse()
}
#' @export
Math.lpsugar_sparse_matrix <- function(x, ...) {
    NextMethod() |> as_sparse()
}


# Utils -----------------------

is_zero <- function(x) {
    UseMethod("is_zero")
}
#' @export
is_zero.default <- function(x) {
    if (is.numeric(x)) {
        all(x == 0)
    } else {
        FALSE
    }
}
#' @export
is_zero.slam_triplet_matrix <- function(x) {
    length(x$v) == 0L
}


bind_simple_triplet_matrices <- function(mats) {
    # TODO Consider using the other function.
    rlang::exec(rbind, !!!mats)
}
# Slightly faster, but currently unused.
bind_simple_triplet_matrices_2 <- function(mats) {
    out <- mats[[1]]
    rn_out <- rownames(out) %||% rep("", nrow(out))
    cn_out <- colnames(out)
    
    if (length(mats) >= 2L) for (k in 2:length(mats)) {
        mk <- mats[[k]]
        rn <- rownames(mk) %||% rep("", nrow(mk))
        
        out <- slam::simple_triplet_matrix(
            i = c(out$i, mk$i + nrow(out)),
            j = c(out$j, mk$j),
            v = c(out$v, mk$v),
            nrow = nrow(out) + nrow(mk),
            ncol = ncol(out)
        )
        
        rn_out <- c(rn_out, rn)
        cn_out <- cn_out %||% colnames(mk)
    }
    
    if (!all(rn_out == "")) {
        rownames(out) <- rn_out
    }
    
    colnames(out) <- cn_out
    out
}
