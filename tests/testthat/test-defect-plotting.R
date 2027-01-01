# Regression tests for four plotting defects:
# 1. grouped-binomial observed counts plotted against fitted probabilities;
# 2. agri_plot_means(specs = ~ trt) failing on the documented formula form;
# 3. stacked category labels landing in another category's segment/colour;
# 4. agri_plot_regression() failing ("object 'block' not found") under RCBD.

.defect_layer_data <- function(p, geom) {
  # geom_jitter() is a GeomPoint with PositionJitter in current ggplot2.
  is_layer <- function(z) {
    if (identical(geom, "GeomJitter"))
      return(inherits(z$position, "PositionJitter"))
    if (identical(geom, "GeomPoint"))
      return(identical(class(z$geom)[1L], "GeomPoint") &&
             !inherits(z$position, "PositionJitter"))
    identical(class(z$geom)[1L], geom)
  }
  idx <- which(vapply(p$layers, is_layer, logical(1)))
  if (length(idx) != 1L) return(NULL)
  ggplot2::ggplot_build(p)$data[[idx]]
}

.defect_binomial <- function() {
  d <- data.frame(
    trt = factor(rep(c("A", "B"), each = 6L)),
    s = c(29L, 31L, 33L, 30L, 32L, 34L, 37L, 39L, 41L, 38L, 40L, 43L),
    n = 50L
  )
  list(
    data = d,
    model = agri_model(d, response = "s", denominator = "n",
                       formula = cbind(s, n - s) ~ trt,
                       family = "binomial", engine = "stats")
  )
}

test_that("grouped-binomial observed points are proportions s/n, not counts", {
  for (pkg in c("ggplot2", "emmeans")) skip_if_not_installed(pkg)
  fx <- .defect_binomial()
  p <- agri_plot_means(fx$model, specs = "trt")
  jitter <- .defect_layer_data(p, "GeomJitter")
  expect_false(is.null(jitter))
  # Observed y must be s/n in [0, 1], on the same scale as the fitted
  # probabilities (diamonds), never the raw counts 29-43.
  expect_equal(sort(jitter$y), sort(fx$data$s / fx$data$n))
  expect_true(all(jitter$y >= 0 & jitter$y <= 1))
  points <- .defect_layer_data(p, "GeomPoint")
  expect_true(all(points$y >= 0 & points$y <= 1))
  expect_match(p$labels$caption, "observed proportions \\(s/n\\)", fixed = FALSE)
  expect_match(attr(p, "agri_alt_text"), "observed proportions \\(s/n\\)", fixed = FALSE)
})

test_that("agri_plot_means accepts formula and character specs, dispatcher included", {
  for (pkg in c("ggplot2", "emmeans")) skip_if_not_installed(pkg)
  fx <- .defect_binomial()
  p_formula <- agri_plot_means(fx$model, specs = ~ trt)
  p_char <- agri_plot_means(fx$model, specs = "trt")
  p_dispatch <- agri_plot(fx$model, type = "means", specs = ~ trt)
  y_of <- function(p) sort(.defect_layer_data(p, "GeomPoint")$y)
  expect_equal(y_of(p_formula), y_of(p_char))
  expect_equal(y_of(p_dispatch), y_of(p_char))
  expect_equal(sort(.defect_layer_data(p_formula, "GeomJitter")$y),
               sort(fx$data$s / fx$data$n))
  # Recorded posthoc object plus an explicit formula specs also works.
  ph <- agri_means(fx$model, specs = ~ trt)
  expect_s3_class(agri_plot_means(ph, specs = ~ trt), "ggplot")
  expect_s3_class(agri_plot_means(ph), "ggplot")
  # Unsupported specs forms fail clearly instead of truncating or sprintf-ing
  # a language object.
  expect_error(agri_plot_means(fx$model, specs = 42), "character vector.*formula")
  expect_error(agri_plot_means(fx$model, specs = "trt:n"), "plain column names")
  expect_error(agri_plot_means(fx$model, specs = ~ factor(trt)), "Unsupported 'specs' formula")
})

test_that("several specs variables plot as the declared interaction", {
  for (pkg in c("ggplot2", "emmeans")) skip_if_not_installed(pkg)
  d <- expand.grid(A = factor(c("a1", "a2")), B = factor(c("b1", "b2")),
                   rep = 1:4)
  d$n <- 50L
  d$s <- c(20L, 22L, 21L, 23L, 25L, 27L, 26L, 28L,
           30L, 32L, 31L, 33L, 35L, 37L, 36L, 38L)
  m <- agri_model(d, response = "s", denominator = "n",
                  formula = cbind(s, n - s) ~ A * B,
                  family = "binomial", engine = "stats")
  for (sp in list(~ A * B, c("A", "B"))) {
    p <- agri_plot_means(m, specs = sp)
    points <- .defect_layer_data(p, "GeomPoint")
    expect_equal(nrow(points), 4L)                 # one per A:B combination
    expect_equal(sort(unique(points$x)), 1:4)
    expect_identical(p$labels$x, "A:B")            # interaction declared
    expect_match(p$labels$caption, "declared interaction A:B", fixed = TRUE)
    expect_match(attr(p, "agri_alt_text"), "declared interaction A:B", fixed = TRUE)
    jitter <- .defect_layer_data(p, "GeomJitter")
    expect_equal(sort(jitter$y), sort(d$s / d$n))  # still proportions
  }
})

test_that("stacked category labels sit inside their own segment and colour", {
  for (pkg in c("ggplot2", "VGAM")) skip_if_not_installed(pkg)
  d <- data.frame(
    trt = factor(rep(c("A", "B"), each = 90L)),
    y = factor(c(rep(c("x", "y", "z"), c(40L, 30L, 20L)),
                 rep(c("x", "y", "z"), c(20L, 35L, 35L))))
  )
  a <- agri_means(agri_multinomial(d, y ~ trt), "trt")
  p <- agri_plot_probabilities(a, "trt", style = "stacked")
  built <- ggplot2::ggplot_build(p)
  cols <- .defect_layer_data(p, "GeomCol")
  text <- .defect_layer_data(p, "GeomText")
  expect_false(is.null(cols))
  expect_false(is.null(text))
  # Fill colours are named by category, in category order.
  fill_values <- p$scales$get_scales("fill")$palette(3L)
  expect_identical(names(fill_values), c("x", "y", "z"))
  # Every label's y lies strictly inside the segment at the same x whose
  # fill is that label's named colour.
  for (i in seq_len(nrow(text))) {
    seg <- cols[cols$x == text$x[i] &
                cols$fill == unname(fill_values[text$label[i]]), , drop = FALSE]
    expect_equal(nrow(seg), 1L)
    expect_gt(text$y[i], seg$ymin)
    expect_lt(text$y[i], seg$ymax)
  }
  # First category at the bottom, stacking order = category order.
  for (xv in sort(unique(cols$x))) {
    seg <- cols[cols$x == xv, , drop = FALSE]
    seg <- seg[order(seg$ymin), , drop = FALSE]
    expect_identical(seg$fill, unname(fill_values[c("x", "y", "z")]))
    expect_equal(seg$ymax - seg$ymin,
                 a$table$estimate[a$table$trt == levels(d$trt)[xv]])
  }
  # Dispatcher inherits the same aligned stacking.
  q <- agri_plot(a, type = "probabilities", specs = "trt", style = "stacked")
  qtext <- .defect_layer_data(q, "GeomText")
  qcols <- .defect_layer_data(q, "GeomCol")
  for (i in seq_len(nrow(qtext))) {
    seg <- qcols[qcols$x == qtext$x[i] &
                 qcols$fill == unname(fill_values[qtext$label[i]]), , drop = FALSE]
    expect_equal(nrow(seg), 1L)
    expect_gt(qtext$y[i], seg$ymin)
    expect_lt(qtext$y[i], seg$ymax)
  }
})

.defect_rcbd <- function(block_effect = c("random", "fixed"), by = NULL) {
  block_effect <- match.arg(block_effect)
  d <- expand.grid(block = factor(1:5), dose = c(0, 50, 100, 150))
  if (!is.null(by)) {
    d <- merge(d, data.frame(cultivar = factor(c("c1", "c2"))))
  }
  d$y <- 20 + 0.3 * d$dose - 0.001 * d$dose^2 +
    c(0, 1.5, -1, 2, -0.5)[as.integer(d$block)] +
    if (is.null(by)) 0 else ifelse(d$cultivar == "c2", 3 - 0.0005 * d$dose^2, 0) +
    ((seq_len(nrow(d)) %% 3L) - 1) * 0.1
  des <- agri_design(d, design = "rcbd", treatment = "dose", block = "block",
                     block_effect = block_effect)
  suppressWarnings(
    agri_regression(d, "y", "dose", model = "quadratic", design = des, by = by)
  )
}

test_that("RCBD regression plot holds block at its reference level (random)", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("glmmTMB")
  r <- .defect_rcbd("random")
  expect_false(is.null(r$agri_model))
  p <- agri_plot_regression(r)   # previously: object 'block' not found
  line <- .defect_layer_data(p, "GeomLine")
  expect_false(is.null(line))
  expect_true(all(is.finite(line$y)))
  # Curve equals the typical-unit prediction at block = reference level 1.
  grid <- data.frame(dose = seq(0, 150, length.out = 200L),
                     block = factor("1", levels = levels(r$data$block)))
  expected <- as.numeric(agri_predict(r$agri_model, newdata = grid,
                                      type = "typical"))
  expect_equal(line$y[order(line$x)], expected)
  # Reference level and typical estimand are declared; no band is invented
  # for this engine, and that absence is declared too.
  expect_match(p$labels$caption, "block = 1 \\(reference level", fixed = FALSE)
  expect_match(p$labels$caption, "typical", fixed = TRUE)
  expect_match(attr(p, "agri_alt_text"), "block = 1", fixed = TRUE)
  expect_null(.defect_layer_data(p, "GeomRibbon"))
  expect_match(p$labels$caption, "No uncertainty band", fixed = TRUE)
  # Dispatcher inherits the fix.
  expect_s3_class(agri_plot(r, type = "regression"), "ggplot")
})

test_that("RCBD regression plot with fixed block declares level and valid band", {
  skip_if_not_installed("ggplot2")
  r <- .defect_rcbd("fixed")
  p <- agri_plot_regression(r)   # previously: object 'block' not found
  line <- .defect_layer_data(p, "GeomLine")
  ribbon <- .defect_layer_data(p, "GeomRibbon")
  expect_false(is.null(line))
  expect_false(is.null(ribbon))
  expect_true(all(ribbon$ymin < ribbon$ymax))
  expect_true(all(ribbon$ymin[order(ribbon$x)] <= line$y[order(line$x)] &
                  ribbon$ymax[order(ribbon$x)] >= line$y[order(line$x)]))
  grid <- data.frame(dose = seq(0, 150, length.out = 200L),
                     block = factor("1", levels = levels(r$data$block)))
  expected <- as.numeric(agri_predict(r$agri_model, newdata = grid,
                                      type = "typical"))
  expect_equal(line$y[order(line$x)], expected)
  expect_match(p$labels$caption, "block = 1 \\(reference level\\)", fixed = FALSE)
  expect_match(p$labels$caption, "95% confidence interval for the mean",
               fixed = TRUE)
  expect_match(attr(p, "agri_alt_text"), "block = 1", fixed = TRUE)
})

test_that("regression plot draws one declared curve per by level", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("glmmTMB")
  r <- .defect_rcbd("random", by = "cultivar")
  expect_identical(r$by, "cultivar")
  p <- agri_plot_regression(r)
  line <- .defect_layer_data(p, "GeomLine")
  expect_false(is.null(line))
  expect_equal(length(unique(line$group)), 2L)
  expect_equal(length(unique(line$colour)), 2L)
  expect_match(p$labels$caption, "one curve per cultivar level", fixed = TRUE)
  expect_match(p$labels$caption, "block = 1", fixed = TRUE)
  # Each curve equals its typical prediction at block = 1 for that cultivar.
  for (cv in c("c1", "c2")) {
    grid <- data.frame(dose = seq(0, 150, length.out = 200L),
                       cultivar = factor(cv, levels = c("c1", "c2")),
                       block = factor("1", levels = levels(r$data$block)))
    expected <- as.numeric(agri_predict(r$agri_model, newdata = grid,
                                        type = "typical"))
    # The expected curve must match exactly one of the two drawn curves.
    drawn <- lapply(unique(line$colour),
                    function(cc) sort(line$y[line$colour == cc]))
    expect_true(any(vapply(drawn, function(z) isTRUE(all.equal(z, sort(expected))),
                           logical(1))))
  }
})
