library(knitr)
library(kableExtra)
library(Ecdat)

data("BudgetUK", package = "Ecdat")
dane_budget <- BudgetUK
opis_zmiennych <- data.frame(
  Zmienna = names(dane_budget),
  Typ = sapply(dane_budget, function(x) class(x)[1]),
  Opis = c(
    "Udział wydatków na żywność w całkowitych wydatkach",
    "Udział wydatków na paliwo",
    "Udział wydatków na odzież",
    "Udział wydatków na alkohol",
    "Udział wydatków na transport",
    "Udział wydatków na pozostałe dobra",
    "Całkowite wydatki gospodarstwa domowego (GBP)",
    "Całkowity dochód netto gospodarstwa domowego (GBP)",
    "Wiek głowy gospodarstwa domowego",
    "Liczba dzieci w gospodarstwie domowym"
  ),
  check.names = FALSE
)
opis_zmiennych$Typ[opis_zmiennych$Zmienna == "children"] <- "factor"
tab_latex <- kable(
  opis_zmiennych,
  format = "latex",
  caption = "Opis zmiennych w zbiorze BudgetUK",
  label = "Zmienne_opis",
  booktabs = TRUE,
  row.names = FALSE,
  align = c("l", "l", "l"),
  escape = TRUE
) %>%
  kable_styling(latex_options = "hold_position") %>%
  column_spec(3, width = "8cm")
