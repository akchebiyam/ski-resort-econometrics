# ============================================================
# THE PRICE OF POWDER: SKI RESORT PRICE ANALYSIS
# ============================================================
# Run 01_prepare_ski_resorts.R first so ski_resorts_clean.csv exists.
# Then set this folder as the working directory and run:
#   source("02_analyze_ski_resorts.R")
#
# Packages used for diagnostics (install once if needed):
#   install.packages(c("car", "lmtest", "sandwich"))
# The script still runs the core models and benchmarking without them.

clean_file <- "ski_resorts_clean.csv"
if (!file.exists(clean_file)) {
  stop("Cannot find ", clean_file, ". Run 01_prepare_ski_resorts.R first.")
}

ski <- read.csv(clean_file, stringsAsFactors = FALSE)

have <- function(pkg) requireNamespace(pkg, quietly = TRUE)

# ---------- 1. Descriptive statistics ----------

cat("Resorts in analysis file:", nrow(ski), "\n")
cat("Ticket price (USD): mean", round(mean(ski$price_usd_2022), 1),
    "median", round(median(ski$price_usd_2022), 1),
    "min", round(min(ski$price_usd_2022)),
    "max", round(max(ski$price_usd_2022)), "\n\n")

price_by_continent <- aggregate(price_usd_2022 ~ continent, data = ski,
                                FUN = function(x) c(n = length(x),
                                                    mean = mean(x),
                                                    median = median(x)))
print(price_by_continent)

# ---------- 2. Regression models (dependent variable: log price in euros) ----------
# We build up from a size-only model to a full model that adds terrain,
# infrastructure, amenities, and continent (a categorical variable).

m1 <- lm(log_price_eur ~ log_total_slopes_km, data = ski)

m2 <- lm(log_price_eur ~ log_total_slopes_km + log_vertical_drop_m +
           log_lift_capacity, data = ski)

m3 <- lm(log_price_eur ~ log_total_slopes_km + log_vertical_drop_m +
           log_lift_capacity + difficult_share + amenity_count +
           has_night_skiing, data = ski)

# Continent is the categorical variable; Europe is the reference group.
ski$continent <- relevel(factor(ski$continent), ref = "Europe")
m4 <- lm(log_price_eur ~ log_total_slopes_km + log_vertical_drop_m +
           log_lift_capacity + difficult_share + amenity_count +
           has_night_skiing + continent, data = ski)

cat("\nModel fit (adjusted R-squared):\n")
cat("  M1 size only           :", round(summary(m1)$adj.r.squared, 3), "\n")
cat("  M2 + infrastructure    :", round(summary(m2)$adj.r.squared, 3), "\n")
cat("  M3 + terrain/amenities :", round(summary(m3)$adj.r.squared, 3), "\n")
cat("  M4 + continent         :", round(summary(m4)$adj.r.squared, 3), "\n\n")

# Model fit from the project run (adjusted R-squared):
#   M1 size only           : 0.271
#   M2 + infrastructure    : 0.314
#   M3 + terrain/amenities : 0.460
#   M4 + continent         : 0.647
# Adding where a resort sits (continent) and how hard its terrain is moves the
# model from explaining about a quarter of price differences to about two thirds.

# ---------- 3. Diagnostics ----------

# Heteroskedasticity-robust (HC1) standard errors for the full model.
if (have("sandwich") && have("lmtest")) {
  robust <- lmtest::coeftest(m4, vcov = sandwich::vcovHC(m4, type = "HC1"))
  cat("Full model with robust (HC1) standard errors:\n")
  print(robust)
  bp <- lmtest::bptest(m4)
  cat("\nBreusch-Pagan test:  LM =", round(bp$statistic, 1),
      " df =", bp$parameter, " p =", signif(bp$p.value, 3), "\n")
} else {
  cat("Full model (classical standard errors; install sandwich + lmtest for robust SE):\n")
  print(summary(m4)$coefficients)
}

# Multicollinearity: variance inflation factors.
if (have("car")) {
  cat("\nVariance inflation factors (full model):\n")
  print(round(car::vif(m4), 2))
}

# Influential observations: Cook's distance.
cooks <- cooks.distance(m4)
cat("\nMost influential resorts (Cook's distance):\n")
print(head(ski[order(-cooks), c("resort", "country", "price_usd_2022")], 5))

# ---------- 4. Price benchmarking ----------
# Predicted price, actual price, and the gap, using the full model.
# Back-transform from log euros with a Duan smearing adjustment, then to USD.

ski_fit <- ski[complete.cases(ski[, c("log_price_eur", "log_total_slopes_km",
  "log_vertical_drop_m", "log_lift_capacity", "difficult_share",
  "amenity_count", "has_night_skiing", "continent")]), ]

ski_fit$fitted_log <- predict(m4, ski_fit)
smearing <- mean(exp(residuals(m4)))
ski_fit$pred_eur  <- exp(ski_fit$fitted_log) * smearing
ski_fit$pred_usd  <- ski_fit$pred_eur * 1.0534
ski_fit$gap_usd   <- ski_fit$price_usd_2022 - ski_fit$pred_usd

cat("\nResorts charging the most ABOVE the model's prediction:\n")
print(head(ski_fit[order(-ski_fit$gap_usd),
          c("resort", "country", "price_usd_2022", "pred_usd", "gap_usd")], 6))

cat("\nResorts charging the most BELOW the model's prediction:\n")
print(head(ski_fit[order(ski_fit$gap_usd),
          c("resort", "country", "price_usd_2022", "pred_usd", "gap_usd")], 6))

write.csv(ski_fit, "ski_resorts_benchmarked.csv", row.names = FALSE)
cat("\nDone. Wrote ski_resorts_benchmarked.csv\n")


# ============================================================
# RENDERED OUTPUT FROM THIS SCRIPT (from the project run, n = 490)
# ------------------------------------------------------------
# Coefficients are identical whether produced by lm() or the equivalent
# matrix calculation; standard errors below are HC1 robust. These are the
# numbers used on the slides.
#
# --- Descriptive statistics ---
# Resorts in analysis file: 490
# Ticket price (USD): mean 52.3  median 48.5  min 15  max 149
#
#   continent        n   mean   median
#   North America   97   81.9   73.7
#   Oceania          9   74.1   78.0
#   South America    7   59.7   60.0
#   Europe         357   44.1   45.3
#   Asia            20   41.2   43.2
#
# --- Full model (M4), dependent variable = log price in euros, n = 487 ---
# Reference continent = Europe.  R-squared = 0.654,  adjusted R-squared = 0.647
#
#   term                       estimate   robust SE   t      p
#   (Intercept)                 1.9190     0.2335      8.22   <0.001
#   log_total_slopes_km         0.0501     0.0255      1.97    0.049
#   log_vertical_drop_m         0.0858     0.0251      3.42   <0.001
#   log_lift_capacity           0.0819     0.0279      2.93    0.003
#   difficult_share             0.3093     0.1141      2.71    0.007
#   amenity_count               0.0912     0.0271      3.37   <0.001
#   has_night_skiing           -0.1274     0.0361     -3.53   <0.001
#   continentAsia              -0.1135     0.0891     -1.27    0.203  (n.s.)
#   continentNorth America      0.5511     0.0415     13.29   <0.001
#   continentOceania            0.6085     0.0485     12.54   <0.001
#   continentSouth America      0.1739     0.0809      2.15    0.032
#
# Reading the coefficients (log dependent variable):
#   * continentNorth America 0.551  ->  exp(0.551) - 1 = about 73% higher
#     ticket price than a comparable European resort.
#   * amenity_count 0.091  ->  about 9.5% more per added amenity.
#   * difficult_share 0.309  ->  shifting terrain from none to all expert runs
#     is worth about 36% on price.
#   * has_night_skiing -0.127  ->  resorts with night skiing charge about 12%
#     less, since these tend to be smaller local hills.
#   * log size terms are read per 10% change (coefficient x 0.1).
#
# --- Diagnostics ---
# Variance inflation factors (no multicollinearity problem, all < 4):
#   log_total_slopes_km 3.90   log_lift_capacity 3.79   log_vertical_drop_m 1.39
#   difficult_share 1.23       amenity_count 1.20
# Breusch-Pagan test: LM about 46.8, df 10, p < 0.001 -> heteroskedasticity present,
#   which is why the standard errors above are HC1 robust.
# Most influential resorts (Cook's distance): Gudauri (Georgia), Pizol (CH),
#   Erciyes (Turkey), Las Lenas (Argentina). Kept in the model; they are real
#   low-price or outlier resorts, not data errors.
#
# --- Price benchmarking (full model, back-transformed to USD) ---
# Charges the most ABOVE the model's prediction:
#   Aspen Highlands, US     actual 131   predicted  79   gap +51
#   Wasserngrat (Gstaad),CH actual  57   predicted  29   gap +28
#   Wispile (Gstaad), CH    actual  57   predicted  31   gap +25
#   La Grave, France        actual  52   predicted  30   gap +22
#
# Charges the most BELOW the model's prediction:
#   Rosa Khutor, Russia     actual  23   predicted  54   gap -31
#   Gudauri, Georgia        actual  15   predicted  40   gap -25
#   Erciyes, Turkey         actual  18   predicted  39   gap -21
#   Vitosha, Bulgaria       actual  19   predicted  38   gap -19
#
# Takeaway: prices above the line tend to reflect brand, demand, or service that
# the physical data does not capture; prices below the line cluster in emerging
# ski markets in the Caucasus, Balkans, and Eastern Europe.
# ============================================================
