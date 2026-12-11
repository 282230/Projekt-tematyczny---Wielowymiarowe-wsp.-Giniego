library("readxl")
library("DescTools")
library("ggplot2")
library("Ecdat")

data("BudgetUK", package = "Ecdat")

food <- BudgetUK$wfood * BudgetUK$totexp
fuel <- BudgetUK$wfuel * BudgetUK$totexp
clothes <- BudgetUK$wcloth * BudgetUK$totexp
alcohol <- BudgetUK$walc * BudgetUK$totexp
transport <- BudgetUK$wtrans * BudgetUK$totexp
other <- BudgetUK$wother * BudgetUK$totexp

E.food <- mean(food, na.rm = TRUE)
E.fuel <- mean(fuel, na.rm = TRUE)
E.clothes <- mean(clothes, na.rm = TRUE)
E.alcohol <- mean(alcohol, na.rm = TRUE)
E.transport <- mean(transport, na.rm = TRUE)
E.other <- mean(other, na.rm = TRUE)

lista_wydatkow <- list(food = food, fuel = fuel, clothes = clothes, 
                       alcohol = alcohol, transport = transport, other = other)
lista_srednich <- list(food = E.food, fuel = E.fuel, clothes = E.clothes, 
                       alcohol = E.alcohol, transport = E.transport, other = E.other)

nazwy <- names(lista_wydatkow)
n <- length(nazwy)
m <- length(food)
#macierz GMD ze wzoru C-N
macierz_GMD <- matrix(NA, nrow = n, ncol = n, dimnames = list(nazwy, nazwy))

for (i in 1:n) {
  for (j in 1:n) {
    if (i == j) {
      #nie chcemy robic zmiennej samej z soba
      macierz_GMD[i, j] <- NA
    } else {
      L_temp <- pmin(lista_wydatkow[[i]], lista_wydatkow[[j]], na.rm = TRUE)
      U_temp <- pmax(lista_wydatkow[[i]], lista_wydatkow[[j]], na.rm = TRUE)
      
      E_L_temp <- mean(L_temp, na.rm = TRUE)
      E_U_temp <- mean(U_temp, na.rm = TRUE)
      
      GMD_temp <- E_U_temp - E_L_temp
      macierz_GMD[i, j] <- GMD_temp
    }
  }
}


kopulaEstGMD <- function(x, y, m) {
  u1 <- rank(x, ties.method = "average") / (m + 1)
  u2 <- rank(y, ties.method = "average") / (m + 1)
  
  t_sorted <- sort(unique(c(x, y)))
  t_left <- t_sorted[-length(t_sorted)]
  dt <- diff(t_sorted)
  
  Fx <- ecdf(x)(t_left)
  Fy <- ecdf(y)(t_left)
  
  Cn_vals <- colMeans(outer(u1, Fx, "<=") & outer(u2, Fy, "<="))
  
  sum((Fx + Fy - 2 * Cn_vals) * dt)
}

macierz_GMD_kopula <- matrix(NA, nrow = n, ncol = n, dimnames = list(nazwy, nazwy))

for (i in 1:n) {
  for (j in 1:n) {
    if (i < j) {
      x <- kopulaEstGMD(lista_wydatkow[[i]], lista_wydatkow[[j]], m)
      macierz_GMD_kopula[i, j] <- x
      macierz_GMD_kopula[j, i] <- x
    }
  }
}


round(macierz_GMD, 4)
round(macierz_GMD_kopula, 4)
macierz_GMD - macierz_GMD_kopula
