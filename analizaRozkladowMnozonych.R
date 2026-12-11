library("ggplot2")
library("Ecdat")

data("BudgetUK", package = "Ecdat")

dane.pomnozone <- data.frame(
  "food" = BudgetUK$wfood * BudgetUK$totexp,
  "fuel" = BudgetUK$wfuel * BudgetUK$totexp,
  "clothes" = BudgetUK$wcloth * BudgetUK$totexp,
  "alcohol" = BudgetUK$walc * BudgetUK$totexp,
  "transport" = BudgetUK$wtrans * BudgetUK$totexp,
  "other" = BudgetUK$wother * BudgetUK$totexp)


statystyki <- data.frame(
  "Zmienna" = names(dane.pomnozone),
  "Minimum" = sapply(dane.pomnozone, min, na.rm = TRUE),
  "Q1" = sapply(dane.pomnozone, quantile, probs = 0.25, na.rm = TRUE),
  "Mediana" = sapply(dane.pomnozone, median, na.rm = TRUE),
  "Średnia" = sapply(dane.pomnozone, mean, na.rm = TRUE),
  "Q3" = sapply(dane.pomnozone, quantile, probs = 0.75, na.rm = TRUE),
  "Maksimum" = sapply(dane.pomnozone, max, na.rm = TRUE),
  "Odchylenie standardowe" = sapply(dane.pomnozone, sd, na.rm = TRUE),
  check.names = FALSE
)
print(statystyki, row.names = FALSE, digits = 2)





