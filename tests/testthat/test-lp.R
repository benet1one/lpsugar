
test_that("printing", {
    withr::local_package("ROI.plugin.highs")
    p <- lp_problem() |>
        lp_variable(x, lower = 0) |>
        lp_variable(y, lower = 0, integer = TRUE) |>
        lp_alias(two_x = 2*x) |>
        lp_maximize(x + y) |>
        lp_constraint(
            x + 2*y <= 10,
            2*x + y <= 10
        )

    s <- lp_solve(p, solver = "highs")
    expect_snapshot(p)
    expect_snapshot(s)


    plong <- lp_problem() |>
        lp_variable(x[1:1000]) |>
        lp_minimize(x[2]) |>
        lp_constraint(
            for (i in 1:2) for (j in 1:3) i+j <= x[i*j]
        )

    expect_snapshot(plong)
})

test_that("solving with multivariate bounds", {
    withr::local_package("ROI.plugin.highs")
    s <- lp_problem() |>
        lp_variable(x[1:2, 1:2], lower = matrix(1:4, 2, 2), upper = 10) |>
        lp_minimize(x[1] + x[2] + x[3] - x[4]) |>
        lp_solve(solver = "highs")

    expect_equal(
        s$variables$x,
        matrix(c(1, 2, 3, 10), 2, 2),
        ignore_attr = TRUE
    )
    
    expect_error(
        lp_problem() |> lp_var(x[1:2, 1:3, 1:5], lower = matrix(0, 3, 2)),
        paste(
            r"(`dim\(lower\)` different from `dim\(x\)`.)",
            r"(`dim\(lower\)` = \(3, 2\))",
            r"(`dim\(x\)` = \(2, 3, 5\))",
            sep = ".*"
        )
    )
    expect_error(
        lp_problem() |> lp_var(ay_yo[1:7], fixed = matrix(0, 3, 2)),
        paste(
            r"(`dim\(fixed\)` different from `dim\(ay_yo\)`.)",
            r"(`dim\(fixed\)` = \(3, 2\))",
            r"(`dim\(ay_yo\)` = \(7))",
            sep = ".*"
        )
    )
})

test_that("feasible", {
    withr::local_package("ROI.plugin.highs")
    no_obj <- lp_problem() |>
        lp_variable(x, lower = 5, upper = 10)

    expect_error(
        lp_solve(no_obj, solver = "highs"),
        "Must define an objective function"
    )

    p <- no_obj |> lp_minimize(0)
    expect_snapshot(p)
    
    s <- no_obj |> lp_minimize(0) |> lp_solve(solver = "highs")
    f <- no_obj |> lp_find_feasible(solver = "highs")

    expect_equal(s, f)
})

test_that("no variables", {
    expect_error(
        lp_problem() |> lp_min(0) |> lp_solve(solver = "highs"),
        "no variables"
    )
})

test_that("pretty solution optimal", {
    withr::local_package("ROI.plugin.highs")
    r <- letters[1:2]
    c <- LETTERS[1:3]
    len1set <- c("s")

    p <- lp_problem() |>
        lp_variable(x[r, c], binary = TRUE) |>
        lp_variable(y[len1set]) |>
        lp_alias(total = sum(x)) |>
        lp_maximize(total + 1)

    s <- lp_solve(p, solver = "highs")

    expect_equal(s$status$code, 0)
    expect_equal(s$objective, s$aliases$total + 1)

    expect_equal(
        dimnames(s$variables$x),
        list(r = r, c = c)
    )

    expect_equal(
        dimnames(s$variables$y),
        list("len1set" = "s")
    )

    ## Even if the variable is an integer, the storage mode needs to be double
    ## so it supports infinity.
    expect_equal(
        storage.mode(s$variables$x),
        "double"
    )

    sl <- lp_solve(p, solver = "highs", binary_as_logical = TRUE)

    expect_equal(
        storage.mode(sl$variables$x),
        "logical"
    )
})

test_that("infeasible", {
    withr::local_package("ROI.plugin.highs")
    p <- lp_problem() |>
        lp_variable(z[1:3]) |>
        lp_alias(a = 2*z[1]) |>
        lp_constraint(z <= z - 1)

    s <- lp_find_feasible(p, solver = "highs")
    expect_snapshot(s)
})

test_that("unbounded", {
    withr::local_package("ROI.plugin.highs")

    p_unb <- lp_problem() |>
        lp_variable(y[1:2]) |>
        lp_min(y[1])

    s3 <- lp_solve(p_unb, solver = "highs")
    expect_equal(s3$status$code, 1)
})

test_that("binary bounds", {
    withr::local_package("ROI.plugin.highs")
    set <- letters[1:2]
    l <- c(0, 0.7) |> parameter(set)
    u <- c(
        0.8, 1,
        1, 1
    ) |> parameter(set, set)

    s <- lp_problem() |>
        lp_var(x[set, set], binary = TRUE, upper = u) |>
        lp_var(y[set], binary = TRUE, lower = l) |>
        lp_max(sum(x) - sum(y)) |>
        lp_solve(solver = "highs")

    expect_equal(s$variables$x, floor(u), ignore_attr = TRUE)
    expect_equal(s$variables$y, ceiling(l), ignore_attr = TRUE)
})

test_that("no applicable solver", {
    # No suggested solver for quadratic objective + integer variables
    p <- lp_problem() |>
        lp_var(x, integer = TRUE) |>
        lp_min(x^2)

    expect_error(
        lp_solve(p),
        "No applicable solver"
    )
})

test_that("changing direction", {
    p <- lp_problem() |> 
        lp_var(x)
    
    expect_no_error({
        maximum(p) <- TRUE
        maximum(p) <- FALSE
        maximum(p) <- NA
    })
    
    expect_error(
        maximum(p) <- c(FALSE, TRUE),
        "`maximum` must be either `TRUE` or `FALSE`."
    )
})

test_that("solvers", {
    withr::local_package("ROI.plugin.highs")
    withr::local_package("ROI.plugin.nloptr")
    
    p <- lp_problem() |> 
        lp_var(x, upper = 10) |> 
        lp_max(x)
    
    expect_message(
        lp_find_feasible(p),
        "Automatically selected solver 'highs'"
    )
    
    lp_solve(p, solver = c("lows", "mids", "highs"))
    lp_solve(p, solver = c("lows", "mids", "ROI.plugin.highs"))
    
    expect_error(
        lp_solve(p, solver = c("lows", "mids")),
        paste(
            "Could not find solver 'lows'.",
            "Did you forget to load it with `library\\(ROI.plugin.lows\\)",
            sep = ".*"
        )
    )
})

test_that("print solution", {
    withr::local_package("ROI.plugin.highs")
    
    s <- lp_problem() |> 
        lp_var(scalar) |> 
        lp_var(short_mat[1:2, 1:2]) |> 
        lp_var(long_vec[1:80]) |> 
        lp_alias(
            twice_vec = long_vec * 2,
            short_vec = long_vec[1:10]
        ) |> 
        lp_find_feasible(solver = "highs")
    
    expect_snapshot(s)
})

test_that("no robust", {
    p <- lp_problem(robust_index = FALSE) |> 
        lp_var(x[1:2]) |> 
        lp_var(y[1:2]) |> 
        lp_alias(a = bind_vars(x, y, 5:6)) |> 
        lp_alias_manual(
            b[1:2], {
                b[1] = x[1] + y[2]
                b[2] = x[2] + y[1]
            }
        )
    
    expect_false(is_robust_index(p$variables$x$ind))
    expect_false(is_robust_index(p$aliases$a$ind))
    expect_false(is_robust_index(p$aliases$b$ind))
})

test_that("benchmarks work", {
    transportation_benchmark()
    expect_no_error(0)
})
