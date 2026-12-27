# Demand inputs
source("scripts/02_econometric_model.R", local = TRUE)
n <- length(brands)
zero <- numeric(n)
ceiling_rate <- pmin(.15, baseline$high / baseline$p0 - 1)
stopifnot(all(ceiling_rate > 0))

# Category economics
simulate_prices <- function(change, shock = .10, cost_share = .60, elasticities = E) {
  stopifnot(length(change) == n, all(is.finite(change)), all(change > -1),
            length(shock) == 1, shock >= 0, cost_share > 0, cost_share < 1)
  baseline |>
    mutate(move = change, price = p0 * (1 + move), pack = price * oz / 64,
           cost = p0 * cost_share * (1 + shock),
           volume = q0 * exp(drop(elasticities %*% log1p(move))),
           revenue = price * volume, margin = (price - cost) * volume,
           rate = margin / revenue)
}
totals <- function(x) {
  x |> summarise(revenue = sum(revenue), volume = sum(volume),
                 margin = sum(margin), rate = margin / revenue)
}

# Bounded multi-start search
optimize_prices <- function(shock = .10, cost_share = .60, elasticities = E) {
  p <- baseline$p0
  cost <- p * cost_share * (1 + shock)
  loss <- function(x) {
    q <- baseline$q0 * exp(drop(elasticities %*% x))
    -sum((p * exp(x) - cost) * q)
  }
  gradient <- function(x) {
    q <- baseline$q0 * exp(drop(elasticities %*% x))
    sales <- p * exp(x) * q
    -sales - drop(crossprod(elasticities, sales - cost * q))
  }
  limit <- log1p(ceiling_rate)
  starts <- list(zero, limit / 2, limit, pmin(log1p(shock), limit))
  fits <- lapply(starts, function(start) {
    optim(start, loss, gradient, method = "L-BFGS-B", lower = zero, upper = limit)
  })
  valid <- Filter(function(fit) fit$convergence == 0 && is.finite(fit$value), fits)
  if (!length(valid)) stop("No pricing search converged.")
  best <- valid[[which.min(vapply(valid, function(fit) fit$value, numeric(1)))]]
  stopifnot(best$value <= loss(zero) + 1e-6)
  expm1(best$par)
}

# Volume-protected pilot
pilot_moves <- function(change) {
  response <- drop(E %*% log1p(change))
  cap <- min(c(1, log(.90) / response[response < 0]))
  gap <- function(t) sum(baseline$share * exp(t * response)) - .95
  if (gap(cap) < 0) cap <- uniroot(gap, c(0, cap), tol = 1e-10)$root
  expm1(cap * log1p(change))
}

# Policy comparison
policies <- function(shock = .10, cost_share = .60) {
  moves <- list("Pre-shock" = zero, "Status quo" = zero, "Flat pass-through" = rep(shock, n),
                "Optimized" = optimize_prices(shock, cost_share))
  moves[["Pilot"]] <- pilot_moves(moves[["Optimized"]])
  bind_rows(lapply(names(moves), function(key) {
    simulate_prices(moves[[key]], if (key == "Pre-shock") 0 else shock, cost_share)
  }), .id = NULL) |>
    mutate(policy = factor(rep(names(moves), each = n), levels = names(moves)))
}
compare <- function(x) x |> group_by(policy) |> totals() |> ungroup()
if (sys.nframe() == 0) {
  export_models()
  runs <- policies()
  print(compare(runs))
  write.csv(compare(runs), "outputs/scenarios.csv", row.names = FALSE)
  write.csv(runs, "outputs/products.csv", row.names = FALSE)
}
