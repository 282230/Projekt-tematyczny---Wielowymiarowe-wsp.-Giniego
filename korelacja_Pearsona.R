data("BudgetUK", package = "Ecdat")
dane_budget <- BudgetUK
library(corrplot)
corrplot(cor(dane_budget))
zmienne_opisowe <- dane_budget[, c(
  "wfood", "wfuel", "wcloth",
  "walc", "wtrans", "wother"
)]
corrplot(cor(zmienne_opisowe))
