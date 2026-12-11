library(Ecdat)
library(dplyr)
library(knitr)
library(kableExtra)
data("BudgetUK", package = "Ecdat")
dane_budget <- BudgetUK
liczba_obserwacji <- nrow(dane_budget)
liczba_zmiennych <- ncol(dane_budget)
braki_budget <- sum(is.na(dane_budget))
zm_num <- dane_budget %>% select(where(is.numeric))
stat_fun <- function(x) {
  c(Min = min(x),
    Q1 = quantile(x, 0.25, names = FALSE),
    Mediana = median(x),
    Srednia = mean(x),
    Q3 = quantile(x, 0.75, names = FALSE),
    Max = max(x),
    SD = sd(x))
}
tab_opis <- as.data.frame(t(sapply(zm_num, stat_fun)))
tab_opis <- cbind(Zmienna = rownames(tab_opis), round(tab_opis, 3))
kable(
  tab_opis,
  format = "latex",
  caption = "Statystyki opisowe zmiennych liczbowych",
  label = "statystyki_opisowe",
  booktabs = TRUE,
  row.names = FALSE,
  align = c("l", rep("r", 8))
) %>%
  kable_styling(latex_options = c("hold_position", "scale_down"))
