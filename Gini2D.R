library("readxl")
library("ggplot2")
library("Ecdat")

dane <- data(BudgetUK)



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

#food i fuel - wzor
L.food.fuel <- pmin(food, fuel, na.rm = TRUE)
U.food.fuel <- pmax(food, fuel, na.rm = TRUE)

E_L.food.fuel <- mean(L.food.fuel, na.rm = TRUE)
E_U.food.fuel <- mean(U.food.fuel, na.rm = TRUE)

GMD.food.fuel <- E_U.food.fuel - E_L.food.fuel
G.food.fuel <- GMD.food.fuel / (E.food + E.fuel)

lista_wydatkow <- list(food = food, fuel = fuel, clothes = clothes, 
                       alcohol = alcohol, transport = transport, other = other)
lista_srednich <- list(food = E.food, fuel = E.fuel, clothes = E.clothes, 
                       alcohol = E.alcohol, transport = E.transport, other = E.other)

nazwy <- names(lista_wydatkow)
n <- length(nazwy)

#macierz do wpisywania wynikow
macierz_G <- matrix(NA, nrow = n, ncol = n, dimnames = list(nazwy, nazwy))

for (i in 1:n) {
  for (j in 1:n) {
    if (i == j) {
      #nie chcemy robic zmiennej samej z soba
      macierz_G[i, j] <- NA
    } else {
      L_temp <- pmin(lista_wydatkow[[i]], lista_wydatkow[[j]], na.rm = TRUE)
      U_temp <- pmax(lista_wydatkow[[i]], lista_wydatkow[[j]], na.rm = TRUE)
      
      E_L_temp <- mean(L_temp, na.rm = TRUE)
      E_U_temp <- mean(U_temp, na.rm = TRUE)
      
      GMD_temp <- E_U_temp - E_L_temp
      macierz_G[i, j] <- GMD_temp / (lista_srednich[[i]] + lista_srednich[[j]])
    }
  }
}

tabela.G <- as.data.frame(macierz_G)
#Dwuwymiarowe współczynniki Giniego G(X, Y)
print(round(tabela.G, 4))

#dodatkowo korelacje miedzy zmiennymi
kat <- data.frame(food, fuel, clothes, alcohol, transport, other)
tabela_korelacji <- round(cor(kat, use = "complete.obs"), 4)
for (i in 1:length(kat)){
  tabela_korelacji[i,i] = NA
}
print(tabela_korelacji)


library("corrplot")
corrplot(as.matrix(tabela_korelacji), 
         method = "color",
         type = "full",
         addCoef.col = "black",
         number.cex = 0.8,
         tl.col = "black",
         tl.srt = 45,
         na.label = "-",
         col = colorRampPalette(c("#921845", "#FFFFFF", "#343C8C"))(200),
         mar = c(0, 0, 2, 0))



corrplot(as.matrix(tabela.G), 
         method = "color", 
         type = "full",
         addCoef.col = "black", 
         number.cex = 0.8,
         tl.col = "black", 
         tl.srt = 45,
         na.label = "-",
         is.corr = FALSE,
         col = colorRampPalette(c("#C4C7DE","#FFFFFF"))(200),
         mar = c(0, 0, 2, 0))