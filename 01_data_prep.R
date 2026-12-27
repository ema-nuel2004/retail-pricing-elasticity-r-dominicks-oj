# Load packages
library(dplyr)
library(tidyr)
library(ggplot2)

# Product dictionary
products <- tibble(
  id = 1:11,
  label = c("Tropicana Premium", "Tropicana Premium", "Florida's Natural",
            "Tropicana", "Minute Maid", "Minute Maid", "Citrus Hill",
            "Tree Fresh", "Florida Gold", "Dominick's", "Dominick's"),
  oz = c(64, 96, 64, 64, 64, 96, 64, 64, 64, 64, 128)
) |>
  mutate(brand = paste(label, oz, "oz"))
brands <- products$brand
prices <- paste0("price", products$id)
logs <- paste0("lp", products$id)

# Store-week panel
data("orangeJuice", package = "bayesm")
raw <- as_tibble(orangeJuice$yx) |> rename(id = brand)
stopifnot(all(raw$id %in% products$id), all(as.matrix(raw[prices]) > 0),
          !anyDuplicated(raw[c("store", "week", "id")]),
          all(count(raw, store, week)$n == length(brands)))
promo <- raw |>
  select(store, week, id, feat, deal) |>
  pivot_wider(names_from = id, values_from = c(feat, deal))
df_oj <- raw |>
  left_join(products, by = "id") |>
  left_join(promo, by = c("store", "week")) |>
  mutate(brand = factor(brand, levels = brands),
         volume = exp(logmove) / 64, log_volume = log(volume),
         price = 64 * as.matrix(raw[prices])[cbind(row_number(), id)],
         log_price = log(price), pack_price = price * oz / 64,
         across(all_of(prices), ~log(.x * 64), .names = "log_{.col}")) |>
  rename_with(~ logs, all_of(paste0("log_", prices))) |>
  arrange(id, store, week)
stopifnot(all(is.finite(df_oj$log_volume)), !anyNA(promo),
          all(abs(df_oj$log_price - as.matrix(df_oj[logs])[
            cbind(seq_len(nrow(df_oj)), df_oj$id)]) < 1e-10))

# Dispersion and volume mix
baseline <- df_oj |>
  group_by(id, brand, oz) |>
  summarise(p0 = weighted.mean(price, volume), q0 = mean(volume),
            mean_price = mean(price), cv = sd(price) / mean_price,
            low = quantile(price, .05), high = quantile(price, .95),
            .groups = "drop") |>
  mutate(share = q0 / sum(q0), shelf = p0 * oz / 64)
weekly <- df_oj |>
  group_by(week) |>
  summarise(units = sum(volume) / n_distinct(store), .groups = "drop") |>
  mutate(cycle = (week - min(week)) %/% 52 + 1,
         period = (week - min(week)) %% 52 + 1)
seasonality <- ggplot(weekly, aes(period, units, color = factor(cycle))) +
  geom_line(linewidth = .85) +
  scale_color_manual(values = c("#0072B2", "#D55E00", "#008765")) +
  labs(x = "Week within 52-week cycle", y = "64 oz equivalents per store",
       color = "Cycle") +
  theme_minimal(base_size = 12) + theme(legend.position = "top")
if (sys.nframe() == 0) {
  print(baseline)
  print(seasonality)
}
