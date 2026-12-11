library("readxl")
library("DescTools")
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

#2 przykladowe koszyki
#I: food+fuel+clothes, II: transport+alcohol+other

#I
X.1.n.I <- pmin(food,fuel,clothes, na.rm = TRUE)
X.n.n.I <- pmax(food,fuel,clothes, na.rm = TRUE)

E.X1nI <- mean(X.1.n.I, na.rm = TRUE)
E.XnnI <- mean(X.n.n.I, na.rm = TRUE)

GMD.I <- E.XnnI - E.X1nI
G.I <- GMD.I / (E.X1nI + E.XnnI)

portfel.I <- food+fuel+clothes
G.p.I <- Gini(portfel.I, na.rm = TRUE)


#II
X.1.n.II <- pmin(transport,alcohol,other, na.rm = TRUE)
X.n.n.II <- pmax(transport,alcohol,other, na.rm = TRUE)

E.X1nII <- mean(X.1.n.II, na.rm = TRUE)
E.XnnII <- mean(X.n.n.II, na.rm = TRUE)

GMD.II <- E.XnnII - E.X1nII
G.II <- GMD.II / (E.X1nII + E.XnnII)

portfel.II <- transport+alcohol+other
G.p.II <- Gini(portfel.II, na.rm = TRUE)

wynik <- data.frame("Portfel" = c("food+fuel+clothes", "transport+alcohol+other"),
                    "Jednowymiarowy Gini" = c(G.p.I, G.p.II),
                    "Wielowymiarowy Gini" = c(G.I, G.II))

print("Trójwymiarowy współczynnik dla przykładowych portfeli")
print(wynik)