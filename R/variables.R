
#' Add a Variable to an [lp_problem()]
#'
#' Define a variable with it's name, dimensions, type, and bounds.
#'
#' @param .problem An [lp_problem()] object.
#' @param definition Name and dimensions of the variable.
#' - If the variable is a scalar, simply type it's name.
#'   - `lp_variable(x)`
#'
#' - If the variable is a vector, type it's name and indices. Indices can also be named.
#'   - `lp_variable( v[1:5] )`
#'   - `lp_variable( v[letters[1:5]] )`
#'   - `lp_variable( v[ind = letters[1:5]] )`
#'   - `ind <- letters[1:5]; lp_variable( v[ind] )`
#'
#'   The last two have the same result.
#'
#' - If the variable is a matrix or n-dimensional array, type it's name and the indices
#' for every dimension ([base::dimnames()]), comma-separated.
#'   - `lp_variable( mat[1:2, 1:3] )`
#'   - `lp_variable( arr[1:2, 1:3, 1:2] )`
#'
#' @param integer Boolean, whether to treat variable as integer.
#' @param binary Boolean, whether to treat variable as binary, \{0, 1\}.
#' @param lower Numeric scalar or array. Lower bound for the variable.
#' @param upper Numeric scalar or array. Upper bound for the variable.
#' @param fixed Numeric array used to fix variables to a certain value. 
#' Wherever `fixed` is `NA`, the variable will remain free. Wherever `fixed` is 
#' a numeric value, the variable will be fixed to that value. Values where
#' `lower == upper` will also be fixed, and do not need to be specified here.
#'
#' @returns The `.problem` with an added variable in `$variables`.
#' The fields of `lp_variable` objects are intended for internal use, modifying them is
#' highly discouraged.
#' - `$name` : String, name of the variable.
#' - `$lower` and `$upper` : Bounds.
#' - `$type` : String. `"C"` if the variable is real/continuous; `"I"` if the variable
#' is integer, and `"B"` if the variable is binary. Note: if a binary variable
#' has custom bounds, it will have a type of `"I"`.
#' - `$integer` and `$binary` : Booleans. If `$binary` is true, then `$integer` is also true.
#'
#' The following fields are meant for internal use only.
#'
#' - `$ind` : Integer array. Indicates which indices correspond to this variable.
#' `NA` values mean the variable is fixed to a value at that position.
#' Meant for internal use only.
#'
#' - `$L` : Numeric matrix of linear coefficients. 
#' The number of rows is the length of the variable, the number
#' of columns is the total amount of variables in the problem.
#' The values represent coefficients that are modified when adding variables or multiplying
#' by a constant. Used for objective, constraints and aliases.
#'
#' - `$A` : Numeric column vector. The number of rows is the length of the variable.
#' The values represent addends, modified when adding the variable and a constant.
#' Used for objective, constraints and aliases.
#'
#' @export
#'
#' @example inst/examples/example_variable.R
lp_variable <- function(.problem, definition,
                        integer = FALSE, binary = FALSE,
                        lower = -Inf, upper = +Inf, fixed = NULL) {
    
    check_problem(.problem)
    
    if (is_nonlinear(.problem)) {
        cli_abort(
            c("Cannot add variables to a nonlinear problem.",
              ">" = "Define all variables before the objective and the constraints"),
            class = "lpsugar_error_add_variables_to_nonlinear"
        )
    }
    
    if (missing(definition)) {
        cli_abort("Argument `definition` is missing, with no default.")
    }
    
    def <- parse_variable_definition({{ definition }})
    name <- def$name
    sets <- def$sets
    
    if (name %in% names(.problem$variables)) {
        cli_abort("Variable `{name}` already exists in this problem.")
    } 
    else if (name %in% names(.problem$aliases)) {
        cli_abort("Cannot override alias `{name}`.")
    }
    
    stopifnot(
        rlang::is_bool(integer),
        rlang::is_bool(binary)
    )
    
    lower <- adjust_bound(lower, "lower", default = -Inf, dim = lengths(sets), var_name = name)
    upper <- adjust_bound(upper, "upper", default = +Inf, dim = lengths(sets), var_name = name)
    
    check_consistent_bounds(lower, upper)
    
    if (binary) {
        if (any(lower > 1)) {
            cli_abort("`lower` bound cannot be greater than 1 for a binary variable.")
        }
        if (any(upper < 0)) {
            cli_abort("`upper` bound cannot be less than 0 for a binary variable.")
        }
        
        integer <- TRUE
        lower <- pmax(lower, 0)
        upper <- pmin(upper, 1)
    }
    
    if (!is.null(fixed)) {
        check_fixed(fixed, dim = lengths(sets), var_name = name)
        pre_fixed_at <- !is.na(fixed)
        pre_fixed_values <- fixed[pre_fixed_at]
        lower[pre_fixed_at] <- pre_fixed_values
        upper[pre_fixed_at] <- pre_fixed_values
    }
    
    fixed_at <- lower == upper
    fixed_values <- lower[fixed_at]
    
    type <- roi_variable_type(
        binary = binary, 
        integer = integer,
        lower = lower,
        upper = upper
    )

    ind <- variable_indices(
        old_n = ncol(.problem), 
        definition = def,
        fixed_at = fixed_at,
        problem = .problem
    )

    attr(.problem, "n_variables") <- max(
        ncol(.problem), 
        ind, 
        na.rm = TRUE
    )
    attr(.problem, "varnames") <- c(
        attr(.problem, "varnames"),
        name_variable(name, sets, fixed_at)
    )
    
    A <- new_A_coef(
        ind = ind, 
        fixed_at = fixed_at, 
        fixed_values = fixed_values
    )
    
    L <- new_L_coef(
        ind = ind,
        ncol = ncol(.problem),
        colnames = variable.names(.problem),
        fixed_at = fixed_at
    )
    
    new_variable <- list(
        name = name,
        lower = lower,
        upper = upper,
        
        type = type,
        integer = integer,
        binary = binary,
        scalar = def$scalar,
        
        abs = FALSE,
        ind = ind,
        L = L,
        A = A
        
    ) |> structure(class = "lp_variable")
    
    .problem$variables <- append(
        .problem$variables,
        list(new_variable) |> rlang::set_names(name)
    )
    
    .problem <- update_variables(.problem, field = "variables")
    .problem <- update_variables(.problem, field = "aliases")
    .problem <- update_objective(.problem)
    .problem <- update_constraints(.problem)
    .problem
}

# Whenever a new variable is added to a problem
# Update $L of other variables/aliases
update_variables <- function(.problem, field = "variables") {
    new_n <- ncol(.problem)
    varnames <- variable.names(.problem)
    vars <- .problem[[field]]
    
    for (i in names(vars)) {
        x <- vars[[i]]
        old_n <- ncol(x$L)
        add_n <- new_n - old_n
        
        if (is_quadratic(x)) for (j in seq_along(x$Q)) {
            x$Q[[j]] <- x$Q[[j]] |> 
                cbind(matrix(0, nrow = old_n, ncol = add_n)) |> 
                rbind(matrix(0, nrow = add_n, ncol = new_n))
            
            rownames(x$Q[[j]]) <- colnames(x$Q[[j]]) <- varnames
        }
        
        x$L <- x$L |> 
            cbind(matrix(0, nrow = nrow(x$L), ncol = add_n)) |> 
            as_nodrop()

        colnames(x$L) <- varnames
        vars[[i]] <- x
    }
    
    .problem[[field]] <- vars
    .problem
}

# Used when any transformation is applied to a variable
# indexing, operations, etc.
transformed_variable <- function(x, check_na = TRUE, call = parent.frame()) {
    x$name    <- NULL
    x$lower   <- NULL
    x$upper   <- NULL
    x$type    <- NULL
    x$integer <- NULL
    x$scalar  <- NULL
    # x$binary is not removed, since it's updated from the transformation
    # fields x$ind, x$L, x$A are necessary
    
    class(x) <- c("transformed_lp_variable", "lp_variable")
    
    if (check_na) {
        any_na <- any(
            length(x$Q) > 0L && anyNA(x$Q),
            anyNA(x$L),
            anyNA(x$A)
        )
        
        if (any_na) {
            cli_abort(
                "NAs or NaNs produced.",
                class = "lpsugar_error_na_result",
                call = call
            )
        }
    }

    return(x)
}

# Alias ----------------------

#' @rdname lp_variable
#' @export
lp_var <- lp_variable


# Methods --------------------

#' @export
print.lp_variable <- function(x, ...) {
    if (x$binary) {
        cat("Binary ")
    } 
    else if (x$integer) {
        cat("Integer ")
    } 
    else {
        cat("Real ")
    }
    
    if (length(x) == 1L) {
        cat("scalar ")
    } 
    else {
        cat("variable ")
    }
    
    cat("'")
    cat(x$name)
    
    if (length(x) > 1L) {
        dnn <- names(dimnames(x))
        dnn[dnn == ""] <- paste0("1:", dim(x)[dnn == ""])
        cat("[", paste(dnn, collapse = ", "), "]", sep = "")
    }
    
    cat("'")
    
    if (all(x$lower == x$lower[1]) && all(x$upper == x$upper[1])) {
        if (x$lower[1] != -Inf && x$upper[1] != +Inf) {
            cat("\n")
            cat(x$lower[1], "<=", x$name, "<=", x$upper[1])
        } 
        else if (x$lower[1] != -Inf) {
            cat("\n", x$name, " >= ", x$lower[1], sep = "")
        } 
        else if (x$upper[1] != +Inf) {
            cat("\n", x$name, " <= ", x$upper[1], sep = "")
        }
    }
    
    cat("\n")
    invisible(x)
}
#' Print method for aliases or transformed variables.
#' @keywords internal
#' @param x An alias or transformed variable.
#' @param full Boolean.
#' If TRUE, prints the relevant fields. If FALSE, prints a compact summary.
#' @param ... Ignored.
#' @export
print.transformed_lp_variable <- function(x, full = length(x$A) <= 20, ...) {
    if (x$abs) {
        cat("| Absolute value of |\n\n")
    }
    
    if (full) {
        fields <- if (is_quadratic(x)) {
            c(c("Q", "L", "A"))
        } else {
            c("L", "A")
        }
        unclass(x)[fields] |> print()
    }
    else {
        if (is_quadratic(x)) {
            l <- length(x$Q)
            nr <- nrow(x$Q[[1]])
            nc <- ncol(x$Q[[1]])
            cat("$Q: List of ",l," matrices (",nr," x ",nc,")\n", sep = "")
        }
        
        nr <- nrow(x$L)
        nc <- ncol(x$L)
        cat("$L: Matrix (",nr," x ",nc,")\n", sep = "")
        
        l <- length(x$A)
        cat("$A: Vector of length ", l, "\n", sep = "")
    }
    
    invisible(x)
}
#' @export
dim.lp_variable <- function(x) {
    dim(x$ind)
}
#' @export
length.lp_variable <- function(x) {
    length(x$ind)
}
#' @export
dimnames.lp_variable <- function(x) {
    dimnames(x$ind)
}
#' @export
names.lp_variable <- function(x) {
    names(x$ind)
}
#' @export
as.logical.lp_variable <- function(x, ...) {
    cli_abort("Variables cannot be coerced to type 'logical'.")
}

# Concatenation --------------------

#' @export
c.lp_variable <- function(..., recursive = TRUE) {
    cli_abort(c(
        "Cannot use `c()` to concatenate `lp_variable`s.",
        ">" = "Use `bind_vars()` instead."
    ))
}

#' Concatenate Variables and Numbers.
#'
#' Bind multiple variables and/or constants together.
#'
#' @param ... Problem variables and/or numeric constants, vectors or arrays.
#' @returns An `lp_variable`.
#' @export
#' @example inst/examples/example_bind_vars.R
bind_vars <- function(...) {
    dots <- rlang::dots_list(..., .ignore_empty = "all")
    dots_expr <- rlang::enexprs(..., .ignore_empty = "all")
    
    nams <- rlang::names2(dots)
    
    if (any(nams != "")) {
        cli_warn("ignoring named arguments in `bind_vars()`")
    }
    
    len0 <- lengths(dots) == 0
    dots <- dots[!len0]
    dots_expr <- dots_expr[!len0]
    
    if (length(dots) == 0) {
        return(numeric())
    }
    
    for (i in seq_along(dots)) {
        x <- dots[[i]]
        
        if (!is_lp_variable(x) && !is.numeric(x)) {
            e <- dots_expr[[i]] |> format1()
            cli_abort(
                "`{e}` is not numeric or an `lp_variable`.",
                class = "lpsugar_error_bind_vars_invalid_class"
            )
        }
        if (is_abs_variable(x)) {
            throw_abs_error()
        }
    }
    
    purrr::reduce(dots, function(x, y) {
        xv <- is_lp_variable(x)
        yv <- is_lp_variable(y)
        
        if (xv && yv) {
            bind_vv(x, y)
        } 
        else if (xv && !yv) {
            bind_vc(x, y)
        } 
        else if (!xv && yv) {
            bind_cv(x, y)
        } 
        else {
            c(x, y)
        }
    })
}
# bind_vars(var, var)
bind_vv <- function(x, y) {
    z <- x
    z$ind <- seq_len(length(x) + length(y)) |> unname()
    
    if (is_robust_index(x$ind)) {
        z$ind <- as_robust_index(z$ind)
    }
    
    if (is_quadratic(x) || is_quadratic(y)) {
        x <- as_quadratic(x)
        y <- as_quadratic(y)
        z$Q <- c(x$Q, y$Q)
    }
    
    z$L <- rbind(x$L, y$L) |> as_nodrop()
    z$A <- rbind(x$A, y$A) |> as_nodrop()
    
    transformed_variable(z, check_na = FALSE)
}
# bind_vars(var, const)
bind_vc <- function(x, y) {
    is_r <- is_robust_index(x$ind)
    
    x$ind <- c(x$ind, numeric(length(y))) |> unname()
    x$ind[] <- seq_along(x$ind)
    
    if (is_r) {
        x$ind <- as_robust_index(x$ind)
    }
    
    if (is_quadratic(x)) {
        yq <- list(x$Q[[1]] * 0) |> rep(length(y))
        x$Q <- c(x$Q, yq)
    }
    
    x$L <- rbind(
        x$L,
        matrix(0, nrow = length(y), ncol = ncol(x$L))
    ) |> as_nodrop()
    
    x$A <- rbind(
        x$A,
        matrix(y, ncol = 1L)
    ) |> as_nodrop()
    
    transformed_variable(x)
}
# bind_vars(const, var)
bind_cv <- function(x, y) {
    i <- c(seq_along(x) + length(y), seq_along(y))
    z <- bind_vc(y, x)[i]
    z$ind <- seq_along(i) |> as_robust_index()
    return(z)
}


# Indexing ----------------------

#' @export
`[.lp_variable` <- function(x, ..., drop = FALSE) {
    if (dots_missing(...)) {
        if (drop) {
            x$ind <- drop(x$ind)
            x <- transformed_variable(x, check_na = FALSE)
        }
        return(x)
    }
    
    i <- x$ind
    i[] <- seq_along(i)
    
    i <- rlang::try_fetch(
        i[..., drop = drop], 
        error = identity
    )
    
    if (rlang::is_condition(i)) {
        dots <- rlang::enexprs(..., .ignore_empty = "none")
        call <- rlang::expr((!!substitute(x))[!!!dots])
        rlang::abort(rlang::cnd_message(i), call = call)
    }
    
    x$ind <- i
    
    if (is_quadratic(x)) {
        x$Q <- x$Q[i]
    }
    
    x$L <- x$L[i, ]
    x$A <- x$A[i, ]
    
    transformed_variable(x, check_na = FALSE)
}
#' @export
`[<-.lp_variable` <- function(x, ..., value) {
    ind <- x$ind
    ind[] <- seq_along(ind)

    if (dots_missing(...)) {
        i <- ind
    }
    else {
        i <- rlang::try_fetch(ind[...], error = identity)
        
        if (rlang::is_condition(i)) {
            dots <- rlang::enexprs(..., .ignore_empty = "none")
            call <- rlang::expr((!!substitute(x))[!!!dots])
            cli_abort(i$message, call = call)
        }
    }

    if (is_abs_variable(value)) {
        throw_abs_error()
    }
    
    if (is_lp_variable(value)) {
        y <- recycle_var(value, length(i))
        
        if (is_quadratic(x) || is_quadratic(y)) {
            x <- as_quadratic(x)
            y <- as_quadratic(y)
            x$Q[i] <- y$Q
        }
        
        x$L[i, ] <- y$L
        x$A[i] <- y$A
        
        x$binary <- x$binary && y$binary
        return(transformed_variable(x, check_na = FALSE))
    } 
    else if (is.numeric(value) || is.logical(value)) {
        y <- recycle_const(as.numeric(value), length(i))
        
        if (is_quadratic(x)) {
            x$Q[i] <- list(x$Q[[1]] * 0) |> rep(length(i))
        }
        
        x$L[i, ] <- 0
        x$A[i] <- y
        
        x$binary <- x$binary && is.logical(value)
        return(transformed_variable(x, check_na = FALSE))
    }
    
    cli_abort(c(
        "Replacement value must be numeric or an <lp_variable>.",
        "x" = "Instead is <{class(value)[1]}>"
    ))
}
#' @export
`[[.lp_variable` <- function(x, ...) {
    cli_abort(c(
        "Double indexing `x[[i]]` not supported for <lp_variable>.",
        ">" = "Use `x[i]` instead."
    ))
}
#' @export
`[[<-.lp_variable` <- function(x, i, value) {
    cli_abort(c(
        "Double indexing `x[[i]]` not supported for <lp_variable>.",
        ">" = "Use `x[i] <- value` instead."
    ))
}

#' @export
rep.lp_variable <- function(x, ...) {
    ind <- rep(seq_along(x), ...)
    x[ind]
}
#' @export
t.lp_variable <- function(x) {
    if (ndim(x) > 2L) {
        cli_abort(c(
            "Variable must be two-dimensional. ",
            ">" = "Index it with `x[..., drop = TRUE]` to drop unnecessary dimensions."
        ))
    } 
    
    if (ndim(x) == 1L) {
        x$ind <- matrix(x$ind, ncol = 1L)
    }
    
    present_ind <- x$ind
    present_ind[] <- seq_along(present_ind)
    present_ind <- t(present_ind)
    present_ind <- c(present_ind)
    
    y <- x[present_ind]
    y$ind <- t(x$ind)
    
    return(y)
}

# Utils ----------------------

# Used in lp_variable()
# Gets variable name, dim, and dimnames/sets
parse_variable_definition <- function(definition) {
    def <- rlang::enquo(definition)
    expr <- rlang::get_expr(def)
    env  <- rlang::get_env(def)
    
    error_msg <- c(
        "Failed to parse variable.",
        "i" = "See `?lp_variable` for details on how to define a variable."
    )
    
    if (rlang::is_string(expr)) {
        sets <- list(scalar = "")
        return(list(name = expr, scalar = TRUE, sets = sets))
    } 
    else if (rlang::is_symbol(expr)) {
        name <- expr |> format()
        sets <- list(scalar = "")
        return(list(name = name, scalar = TRUE, sets = sets))
    } 
    else if (expr[[1]] == quote(`[`)) {
        name <- expr[[2]]
        
        if (!rlang::is_symbol(name) && !rlang::is_string(name)) {
            cli_abort(error_msg, call = parent.frame())
        }
        
        name <- format(name)
        sets_exprs <- as.list(expr[3:length(expr)])
        
        sets_names <- rlang::names2(sets_exprs)
        unnamed <- sets_names == ""
        sets_names[unnamed] <- sets_exprs[unnamed] |> sapply(format1)
        
        for (s in sets_exprs) if (rlang::is_missing(s)) {
            cli_abort("Sets in `{name}[...]` cannot be missing.", call = parent.frame())
        }
        
        sets <- sets_exprs |>
            lapply(eval, envir = env) |>
            rlang::set_names(sets_names)
        
        for (s in seq_along(sets)) {
            check_variable_set(
                set = sets[[s]],
                name = names(sets)[s],
                call = parent.frame()
            )
        }
        
        return(list(name = name, scalar = FALSE, sets = sets))
    }
    
    cli_abort(error_msg, call = parent.frame())
}

# Checks that sets are correctly defined
check_variable_set <- function(set, name, call = environment()) {
    if (length(set) == 0L) {
        cli_abort("Set `{name}` is length 0.", call = call)
    }
    if (!rlang::is_atomic(set)) {
        cli_abort("Set `{name}` is not atomic.", call = call)
    }
    
    nd <- ndim(set, drop = TRUE)
    
    if (nd != 1L) {
        cli_warn(
            "Set `{name}` is {nd}-dimensional, results may be unexpected.", 
            call = call
        )
    }
    
    if (is.numeric(set) && any(set != seq_along(set))) {
        cli_abort(
            c("Numeric sets like `{name}` must go from 1 to n.",
              ">" = "Use character sets for more flexibility."),
            call = call
        )
    }
    
    if (anyDuplicated(set)) {
        duped <- set[duplicated(set)] |> unique() |> sQuote(FALSE)
        
        cli_abort(
            c("Set `{name}` contains duplicated elements.",
              "x" = "Duplicated values: {duped}."),
            call = call
        )
    }
}

# Used in lp_variable()
# Checks that bounds are correctly defined
adjust_bound <- function(bound, bound_name, default, dim, var_name) {
    if (length(bound) == 0L) {
        cli_warn(
            "`{bound_name}` bound is `NULL` or zero-length, setting to {default}.",
            call = parent.frame()
        )
        return(default)
    }
    
    if (length(bound) > 1L && !same_dimensions(bound, dim_y = dim)) {
        cli_abort(
            c("`dim({bound_name})` different from `dim({var_name})`.",
              "*" = "`dim({bound_name})` = {format_dim(bound)}",
              "*" = "`dim({var_name})` = {format_dim(dim = dim)}"),
            call = parent.frame(),
            class = "lpsugar_error_inconsistent_bounds"
        )
    }
    
    if (anyNA(bound)) {
        cli_warn(
            "`{bound_name}` bound containts NA values, setting to {default}.", 
            call = parent.frame()
        )
        bound[is.na(bound)] <- default
    }
    
    if (!is.numeric(bound)) {
        cli_abort(
            "`{bound_name}` bound is not numeric.", 
            call = parent.frame(),
            class = "lpsugar_error_bound_not_numeric"
        )
    }
    
    recycle_const(bound, prod(dim))
}

check_fixed <- function(fixed, dim, var_name) {
    if (!is.numeric(fixed) || any(is.infinite(fixed))) {
        cli_abort(
            "`fixed` must be a finite numeric array.",
            call = parent.frame(),
            class = "lpsugar_error_fixed_non_numeric"
        )
    }
    if (!same_dimensions(fixed, dim_y = dim)) {
        cli_abort(
            c("`dim(fixed)` different from `dim({var_name})`.",
              "*" = "`dim(fixed)` = {format_dim(fixed)}",
              "*" = "`dim({var_name})` = {format_dim(dim = dim)}"),
            call = parent.frame(),
            class = "lpsugar_error_inconsistent_bounds"
        )
    }
}

check_consistent_bounds <- function(lower, upper, call = parent.frame()) {
    err_class <- "lpsugar_error_inconsistent_bounds"
    
    if (any(lower > upper)) {
        l <- lower[1]
        u <- upper[1]
        
        msg <- if (all(lower == l) && all(upper == u)) {
            "`lower` bound ({l}) cannot be greater than `upper` bound ({u})."
        } 
        else {
            "`lower` bound cannot be greater than `upper` bound."
        }
        
        cli_abort(msg, call = parent.frame(), class = err_class)
    } 
    else if (any(lower == +Inf)) {
        cli_abort(
            "`lower` bound cannot be +Inf.",
            call = parent.frame(),
            class = err_class
        )
    } 
    else if (any(upper == -Inf)) {
        cli_abort(
            "`upper` bound cannot be -Inf.",
            call = parent.frame(), 
            class = err_class
        )
    }
}

# Index array of variable.
# Indicates which objective coefficients correspond to this variable.
variable_indices <- function(old_n, definition, fixed_at, problem) {
    if (definition$scalar) {
        if (fixed_at) {
            ind <- NA_integer_
        }
        else {
            ind <- unname(old_n + 1L)
        }
    } 
    else {
        ind <- array(
            dim = lengths(definition$sets),
            dimnames = dimnames_non_numeric(definition$sets)
        )
        ind[!fixed_at] <- seq_along(ind[!fixed_at]) + old_n
    }
    
    if (lp_options(problem)$robust_index) {
        ind <- as_robust_index(ind)
    }
    
    return(ind)
}

new_A_coef <- function(ind, fixed_at, fixed_values) {
    A <- matrix(0, ncol = 1, nrow = length(ind))
    A[fixed_at] <- fixed_values
    as_nodrop(A)
}
new_L_coef <- function(ind, ncol, colnames, fixed_at) {
    L <- matrix(0, ncol = ncol, nrow = length(ind))
    L[!fixed_at, ind[!fixed_at]] <- diag(sum(!fixed_at))
    colnames(L) <- colnames
    as_nodrop(L)
}

# Gives the colnames of $L
# For instance c("x[1,1]", "x[2,1]", ...)
name_variable <- function(name, sets, fixed_at) {
    if (length(sets) == 1L && lengths(sets) == 1L) {
        nams <- name
    } 
    else {
        grid <- do.call(expand.grid, sets)
        index <- .mapply(dots = grid, FUN = paste, MoreArgs = list(sep = ","))
        nams <- paste0(name, "[", index, "]")
    }
    
    nams[!fixed_at]
}

roi_variable_type <- function(binary, integer, lower, upper) {
    # If type is "B", ROI adjusts bounds to be 0 and 1
    # So if any of the bounds is different, the variable should be "I"
    
    if (binary && all(lower == 0) && all(upper == 1)) {
        "B"
    } 
    else if (binary || integer) {
        "I"
    } 
    else {
        "C"
    }
}

# Recycles a variable to length n
# Only when it's length 1 or n
# Faster and safer than rep.lp_variable(x, length.out = n)
recycle_var <- function(x, n) {
    if (length(x) == n) {
        return(x)
    } 
    else if (length(x) == 1L) {
        i <- rep(1L, n)
        x$ind <- x$ind[i]
        
        if (is_quadratic(x)) {
            x$Q <- x$Q[i]
        }
        
        x$L <- x$L[i, ]
        x$A <- x$A[i, ]
        
        return(transformed_variable(x, check_na = FALSE))
    }
    
    cli_abort(
        "Cannot to recycle variable of length {length(x)} to length {n}.",
        class = "lpsugar_error_recycle_length_mismatch"
    )
}

# Recycles a constant to length n
# Only when it's length 1 or n
# Safer than rep(x, length.out = n)
recycle_const <- function(x, n) {
    if (length(x) == n) {
        return(c(x))
    } 
    else if (length(x) == 1L) {
        return(rep(x, n))
    }
    
    cli_abort(
        "Cannot recycle array of length {length(x)} to length {n}.",
        class = "lpsugar_error_recycle_length_mismatch"
    )
}
