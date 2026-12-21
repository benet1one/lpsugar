
test_that("strange variable sets", {
    s <- 1:3
    q <- list(1:4)
    sdup <- c(letters[1:5], letters[2:3])

    expect_error(
        lp_problem() |> lp_var(x[s, q]),
        "Set `q` is not atomic",
    )

    expect_error(
        lp_problem() |> lp_var(x[0:10]),
        "Numeric sets like `0:10` must go from 1 to n"
    )
    
    expect_error(
        lp_problem() |> lp_var(x[sdup]),
        "Duplicated values: 'b' and 'c'."
    )
})

test_that("splice", {
    a <- alist(a = 2*x, b = a+1)
    c <- alist(
        x >= 5,
        k = for (i in 1:3) { i*x <= 2*i }
    )

    p <- lp_problem() |>
        lp_var(x) |>
        lp_alias(!!!a) |>
        lp_constraint(!!!c)

    expect_true(p$aliases$a$L == 2)
    expect_true(p$aliases$a$A == 0)

    expect_true(p$aliases$b$L == 2)
    expect_true(p$aliases$b$A == 1)

    expect_snapshot(p$constraints)
})

test_that("for with no slpit", {
    p <- lp_problem() |>
        lp_var(x) |>
        lp_con(
            mycon = {
                k <- 0
                y <- x
                for (i in 2:4) {
                    k <- k + i
                    y <- y * i
                }
                y <= k
            }
        )

    expect_true(p$constraints$L$v == 24)
    expect_true(p$constraints$rhs == 9)
})

test_that("masking", {
    i <- 4
    p1 <- lp_problem() |>
        lp_var(x) |>
        lp_con(for (i in 1:3) x*!!i <= i)

    expect_snapshot(p1$constraints)

    v <- 3
    p2 <- lp_problem() |>
        lp_var(x) |>
        lp_con(for (i in 1:3) {
            v <- 3*i
            x <= v
        })

    expect_snapshot(p2$constraints)

    x <- 5:7
    p3 <- lp_problem() |>
        lp_var(x[1:3]) |>
        lp_var(i) |>
        lp_alias(s = sum_over(i = 1:3, i * x[i]))

    expect_snapshot(p3$aliases$s)
})

test_that("misc", {
    colvec_set <- matrix(1:3, nrow = 3)
    mat_set <- matrix(1:9, nrow = 3)

    lp_problem() |> lp_var(y[colvec_set])

    expect_warning(
        lp_problem() |> lp_var(y[mat_set]),
        "Set `mat_set` is 2-dimensional, results may be unexpected"
    )

    # This should not throw an error, I guess...
    lp_problem() |> lp_var( uhh[{hey <- 1:3; hey}] )
})

test_that("zero length variable", {
    expect_error(
        lp_problem() |> lp_var(z[1:2, character(0)]),
        r"(Set `character\(0\)` is length 0.)"
    )
})

test_that("fully fixed", {
    withr::local_package("ROI.plugin.highs")
    
    xval <- c(3, 4, 5, 6)
    yval <- c(4, 2, 1, 0)
    
    p <- lp_problem() |> 
        lp_var(x[1:4], lower = xval, upper = xval) |> 
        lp_var(y[1:4], lower = yval, upper = yval) |> 
        lp_max(y[1]) |> 
        lp_con(x + y >= 1)
    
    expect_true(ncol(p) == 0)
    
    expect_error(
        lp_solve(p, solver = "highs"),
        "Problem has no variables"
    )
    
    p2 <- p |> 
        lp_var(z) |> 
        lp_con(z + x[1] <= 2)
    
    s2 <- lp_solve(p2, solver = "highs")
})

test_that("NA/NaN/NULL", {
    p <- lp_problem() |> 
        lp_var(x)
    
    l <- list()
    
    expect_error(
        p |> lp_max(x/0), 
        "NAs or NaNs produced."
    )
    expect_error(
        p |> lp_min(x^2 / 0), 
        "NAs or NaNs produced."
    )
    expect_error(
        p |> lp_con(x <= 0 * Inf), 
        "Right-hand-side `0 \\* Inf` contains NA/NaN values."
    )
    expect_error(
        p |> lp_min(l$nothing * x),
        "Left-hand-side `l\\$nothing` is NULL or length 0."
    )
    expect_error(
        p |> lp_min(2*x < integer(0)),
        "Right-hand-side `integer\\(0\\)` is NULL or length 0."
    )
})

test_that("abs alias", {
    p <- lp_problem() |> 
        lp_var(x[1:3]) |> 
        lp_min(sum(x)) |> 
        lp_alias(ax = abs(x)) |> 
        lp_con(
            for (i in 1:3) x[i] >= -i^2,
            abs = for (i in 1:3) ax[i] <= 2*i
        )
    
    expect_equal(
        nrow(p$constraints["abs"]),
        6L
    )
    expect_equal(
        compute_aliases(p, c(-1, -4, 5)) $ ax,
        c(1, 4, 5),
        ignore_attr = TRUE
    )
})
