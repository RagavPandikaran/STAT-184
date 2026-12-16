# Income and life expectancy across U.S. states, 2022

# 1. Import and inspect the two source table extracts.
income_raw <- read.csv("data/ACS_income_2022.csv", na.strings = c("", "*"))
life_raw <- read.csv("data/CDC_life_expectancy_2022.csv", na.strings = c("", "*"))
dim(income_raw); dim(life_raw)
str(income_raw); str(life_raw)
head(income_raw); head(life_raw)
colSums(is.na(income_raw)); colSums(is.na(life_raw))
sum(duplicated(income_raw)); sum(duplicated(life_raw))

# 2. Clean and restrict to the 50 states (exclude D.C., U.S., Puerto Rico).
income_raw$state <- trimws(income_raw$state)
life_raw$state <- trimws(life_raw$state)
print(setdiff(income_raw$state, state.name))
print(setdiff(life_raw$state, state.name))
stopifnot(!anyDuplicated(income_raw$state), !anyDuplicated(life_raw$state))
income <- subset(income_raw, state %in% state.name)
life <- subset(life_raw, state %in% state.name)
stopifnot(is.numeric(income$median_income), is.numeric(life$life_expectancy))
print(colSums(is.na(income))); print(colSums(is.na(life)))
print(summary(income$median_income)); print(summary(life$life_expectancy))
print(table(life$quartile, useNA = "ifany"))
stopifnot(all(income$median_income > 0), all(life$life_expectancy > 0 & life$life_expectancy < 120))
# Flag potential outliers using the 1.5-IQR rule; retain valid observations.
print(boxplot.stats(income$median_income)$out)
print(boxplot.stats(life$life_expectancy)$out)

# 3. Join on state name and verify the one-to-one match.
print(setdiff(income$state, life$state)); print(setdiff(life$state, income$state))
joined <- merge(income, life, by = "state", all = FALSE)
print(dim(joined))
stopifnot(nrow(joined) == 50, !anyDuplicated(joined$state))
print(colSums(is.na(joined)))
stopifnot(all(complete.cases(joined)))
joined$income_10k <- joined$median_income / 10000

# 4. Explore the variables.
print(summary(joined[c("median_income", "life_expectancy")]))
print(sapply(joined[c("median_income", "life_expectancy")], sd))
correlation <- cor(joined$income_10k, joined$life_expectancy)
print(correlation)

# 5. Fit and inspect a simple linear regression.
model <- lm(life_expectancy ~ income_10k, data = joined)
print(summary(model)); print(confint(model))
joined$residual <- residuals(model)
joined$cooks_distance <- cooks.distance(model)
print(head(joined[order(-joined$cooks_distance), c("state", "residual", "cooks_distance")], 5))
# Sensitivity check: does the slope change substantially without Alaska?
model_no_alaska <- lm(life_expectancy ~ income_10k, data = subset(joined, state != "Alaska"))
print(coef(model_no_alaska))

# 6. Define figures used in the report.
plot_distributions <- function() {
  old <- par(mfrow = c(1, 2), mar = c(4.5, 4.2, 2.5, 1))
  on.exit(par(old))
  hist(joined$median_income / 1000, breaks = seq(50, 100, 10),
       col = "#3A718A", border = "white", right = FALSE, main = "Household income",
       xlab = "Median household income ($1,000s)", ylab = "Number of states")
  hist(joined$life_expectancy, breaks = seq(72, 81, 1),
       col = "#3A718A", border = "white", right = FALSE, main = "Life expectancy",
       xlab = "Life expectancy (years)", ylab = "Number of states")
}
plot_relationship <- function() {
  plot(joined$median_income / 1000, joined$life_expectancy,
       pch = 19, col = "#3A718A", xlab = "Median household income ($1,000s)",
       ylab = "Life expectancy (years)")
  abline(a = coef(model)[1], b = coef(model)[2] / 10, col = "#AA593B", lwd = 2)
  for (s in c("Alaska", "West Virginia", "Hawaii")) {
    i <- which(joined$state == s)
    text(joined$median_income[i] / 1000, joined$life_expectancy[i], s,
         pos = if (s == "Hawaii") 2 else 4, cex = 0.75)
  }
}
plot_diagnostics <- function() {
  old <- par(mfrow = c(1, 2), mar = c(4.5, 4.2, 2.5, 1))
  on.exit(par(old))
  plot(fitted(model), residuals(model), pch = 19, col = "#3A718A",
       xlab = "Fitted life expectancy (years)", ylab = "Residual (years)",
       main = "Residuals vs. fitted values")
  abline(h = 0, lty = 2, col = "#AA593B")
  qqnorm(residuals(model), pch = 19, col = "#3A718A", main = "Normal Q-Q plot")
  qqline(residuals(model), col = "#AA593B", lwd = 2)
}

# Run figures interactively or write all three to a PDF when using Rscript.
if (!interactive()) pdf("Analysis_Plots.pdf", width = 8, height = 4)
plot_distributions()
plot_relationship()
plot_diagnostics()
if (!interactive()) dev.off()
