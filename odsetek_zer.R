library(Ecdat)
library(dplyr)
library(knitr)
library(ggplot2)
data("BudgetUK", package = "Ecdat")
dane_budget <- BudgetUK
zm_wydatki <- dane_budget %>%
  select(wfood, wfuel, wcloth, walc, wtrans, wother)
tab_zera <- data.frame(
  Zmienna = names(zm_wydatki),
  Liczba_zer = sapply(zm_wydatki, function(x) {
    sum(x == 0, na.rm = TRUE)
  }),
  Odsetek_zer = sapply(zm_wydatki, function(x) {
    mean(x == 0, na.rm = TRUE) * 100
  })
)
tab_zera <- tab_zera %>%
  filter(Liczba_zer > 0)
kable(
  tab_zera,
  format = "latex",
  caption = "Występowanie zerowych wartości udziałów wydatków",
  label = "wartosci_zerowe",
  col.names = c("Zmienna", "Liczba zer", "Odsetek zer [%]"),
  digits = 2,
  booktabs = TRUE,
  row.names = FALSE,
  align = c("l", "r", "r"),
  format.args = list(nsmall = 2)
) %>%
  kable_styling(
    latex_options = "hold_position",
    position = "center"
  )
