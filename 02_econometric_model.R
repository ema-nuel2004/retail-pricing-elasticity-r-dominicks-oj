# Load panel
source("scripts/01_data_prep.R", local = TRUE)
library(fixest)

# Model 1: Common slope
m1 <- feols(log_volume ~ log_price + feat + deal | brand + store + week,
            df_oj, vcov = ~store)

# Model 2: Brand slopes
m2 <- feols(log_volume ~ i(brand, log_price) + feat + deal | brand + store + week,
            df_oj, vcov = ~store)

# Model 3: Joint price responses
controls <- setdiff(names(promo), c("store", "week"))
within_week <- sapply(promo[controls], function(x) any(ave(x, promo$week, FUN = function(z) diff(range(z))) > 1e-10))
controls <- controls[within_week]
spec <- as.formula(paste("log_volume ~", paste(c(logs, controls), collapse = " + "),
                         "| store + week"))
m3 <- setNames(lapply(products$id, function(k) {
  feols(spec, df_oj[df_oj$id == k, ], vcov = ~store)
}), brands)
extract_matrix <- function(fun) {
  x <- t(vapply(m3, function(fit) fun(fit)[logs], numeric(length(logs))))
  dimnames(x) <- list(brands, brands)
  stopifnot(all(is.finite(x)))
  x
}
E <- extract_matrix(coef)
SE <- extract_matrix(se)
critical <- qt(.975, n_distinct(df_oj$store) - 1)
effects <- expand_grid(demand = brands, driver = brands) |>
  mutate(estimate = as.vector(t(E)), std_error = as.vector(t(SE)),
         lower = estimate - critical * std_error,
         upper = estimate + critical * std_error)
stopifnot(all(diag(E) < 0), identical(rownames(E), as.character(baseline$brand)))

# Model exports
export_models <- function(folder = "outputs") {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  overview <- etable(m1, m2, headers = c("Common", "By product"),
                     fitstat = ~n + wr2, tex = FALSE)
  write.csv(as.data.frame(overview), file.path(folder, "models.csv"), row.names = FALSE)
  write.csv(effects, file.path(folder, "elasticities.csv"), row.names = FALSE)
}
if (sys.nframe() == 0) export_models()
