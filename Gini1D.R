library("readxl")
library("DescTools")
library("ggplot2")
library("Ecdat")

data("BudgetUK", package = "Ecdat")

income <- BudgetUK$income
food <- BudgetUK$wfood * BudgetUK$totexp
fuel <- BudgetUK$wfuel * BudgetUK$totexp
clothes <- BudgetUK$wcloth * BudgetUK$totexp
alcohol <- BudgetUK$walc * BudgetUK$totexp
transport <- BudgetUK$wtrans * BudgetUK$totexp
other <- BudgetUK$wother * BudgetUK$totexp

G.income <- Gini(income)
G.food <- Gini(food)
G.fuel <- Gini(fuel)
G.clothes <- Gini(clothes)
G.alcohol <- Gini(alcohol)
G.transport <- Gini(transport)
G.other <- Gini(other)

gini_results <- data.frame(
  kategoria = c("Dochód", "Żywność", "Paliwo", "Odzież", "Alkohol", 
                "Transport", "Inne"),
  Wsp_Giniego_1D = as.numeric(c(G.income, G.food, G.fuel, G.clothes, 
                                G.alcohol, G.transport, G.other)))

gini_results_print <- gini_results
gini_results_print$Wsp_Giniego_1D <- round(gini_results_print$Wsp_Giniego_1D, 4)

print("--- Jednowymiarowe indeksy Giniego ---")
print(gini_results_print)

#krzywe lorenza
lc_income <- Lc(income, na.rm = TRUE)
lc_food <- Lc(food, na.rm = TRUE)
lc_fuel <- Lc(fuel, na.rm = TRUE)
lc_clothes <- Lc(clothes, na.rm = TRUE)
lc_alcohol <- Lc(alcohol, na.rm = TRUE)
lc_transport <- Lc(transport, na.rm = TRUE)
lc_other <- Lc(other, na.rm = TRUE)

df_income <- data.frame(p = lc_income$p, L = lc_income$L, kategoria = "Dochód")
df_food <- data.frame(p = lc_food$p, L = lc_food$L, kategoria = "Żywność")
df_fuel <- data.frame(p = lc_fuel$p, L = lc_fuel$L, kategoria = "Paliwo")
df_clothes <- data.frame(p = lc_clothes$p, L = lc_clothes$L, kategoria = "Odzież")
df_alcohol <- data.frame(p = lc_alcohol$p, L = lc_alcohol$L, kategoria = "Alkohol")
df_transport <- data.frame(p = lc_transport$p, L = lc_transport$L, kategoria = "Transport")
df_other <- data.frame(p = lc_other$p, L = lc_other$L, kategoria = "Inne")

theme_lorenz <- theme_minimal() +
  theme(
    panel.grid.major  = element_blank(), 
    panel.grid.minor  = element_blank(), 
    panel.border      = element_rect(colour = "black", fill = NA, linewidth = 1), 
    axis.line         = element_blank(),
    axis.ticks        = element_line(colour = "black"), 
    axis.ticks.length = unit(0.2, "cm"),
    text              = element_text(color = "black"),
    axis.title        = element_text(size = 11),
    axis.text         = element_text(color = "black", size = 10),
    plot.title        = element_text(hjust = 0.5, face = "bold", size = 12),
    aspect.ratio      = 1
  )

p1 <- ggplot(df_income, aes(x = p, y = L)) +
  geom_abline(intercept = 0, slope = 1, linewidth = 0.8) + 
  geom_line(linewidth = 1.5, color = "#E281A5") +            
  scale_x_continuous(breaks = c(0, 1), labels = c("0", "1"), expand = c(0, 0), limits = c(0, 1)) +
  scale_y_continuous(breaks = c(0, 1), labels = c("0", "1"), expand = c(0, 0), limits = c(0, 1)) +
  labs(title = "Krzywa Lorenza: Dochód (G = 0.2086)", x = "Procent populacji", y = "Procent dochodu") +
  theme_lorenz

p2 <- ggplot(df_food, aes(x = p, y = L)) +
  geom_abline(intercept = 0, slope = 1, linewidth = 0.8) +
  geom_line(linewidth = 1.5, color = "#757CBB") +
  scale_x_continuous(breaks = c(0, 1), labels = c("0", "1"), expand = c(0, 0), limits = c(0, 1)) +
  scale_y_continuous(breaks = c(0, 1), labels = c("0", "1"), expand = c(0, 0), limits = c(0, 1)) +
  labs(title = "Krzywa Lorenza: Żywność (G = 0.1971)", x = "Procent populacji", y = "Procent wydatków") +
  theme_lorenz

p3 <- ggplot(df_fuel, aes(x = p, y = L)) +
  geom_abline(intercept = 0, slope = 1, linewidth = 0.8) + 
  geom_line(linewidth = 1.5, color = "#C8517D") +            
  scale_x_continuous(breaks = c(0, 1), labels = c("0", "1"), expand = c(0, 0), limits = c(0, 1)) +
  scale_y_continuous(breaks = c(0, 1), labels = c("0", "1"), expand = c(0, 0), limits = c(0, 1)) +
  labs(title = "Krzywa Lorenza: Paliwo (G = 0.2874)", x = "Procent populacji", y = "Procent wydatków") +
  theme_lorenz

p4 <- ggplot(df_clothes, aes(x = p, y = L)) +
  geom_abline(intercept = 0, slope = 1, linewidth = 0.8) + 
  geom_line(linewidth = 1.5, color = "#4D559F") +            
  scale_x_continuous(breaks = c(0, 1), labels = c("0", "1"), expand = c(0, 0), limits = c(0, 1)) +
  scale_y_continuous(breaks = c(0, 1), labels = c("0", "1"), expand = c(0, 0), limits = c(0, 1)) +
  labs(title = "Krzywa Lorenza: Odzież (G = 0.5518)", x = "Procent populacji", y = "Procent wydatków") +
  theme_lorenz

p5 <- ggplot(df_alcohol, aes(x = p, y = L)) +
  geom_abline(intercept = 0, slope = 1, linewidth = 0.8) + 
  geom_line(linewidth = 1.5, color = "maroon") +            
  scale_x_continuous(breaks = c(0, 1), labels = c("0", "1"), expand = c(0, 0), limits = c(0, 1)) +
  scale_y_continuous(breaks = c(0, 1), labels = c("0", "1"), expand = c(0, 0), limits = c(0, 1)) +
  labs(title = "Krzywa Lorenza: Alkohol (G = 0.5782)", x = "Procent populacji", y = "Procent wydatków") +
  theme_lorenz

p6 <- ggplot(df_transport, aes(x = p, y = L)) +
  geom_abline(intercept = 0, slope = 1, linewidth = 0.8) +
  geom_line(linewidth = 1.5, color = "#343C8C") +
  scale_x_continuous(breaks = c(0, 1), labels = c("0", "1"), expand = c(0, 0), limits = c(0, 1)) +
  scale_y_continuous(breaks = c(0, 1), labels = c("0", "1"), expand = c(0, 0), limits = c(0, 1)) +
  labs(title = "Krzywa Lorenza: Transport (G = 0.4890)", x = "Procent populacji", y = "Procent wydatków") +
  theme_lorenz

p7 <- ggplot(df_other, aes(x = p, y = L)) +
  geom_abline(intercept = 0, slope = 1, linewidth = 0.8) + 
  geom_line(linewidth = 1.5, color = "#921845") +            
  scale_x_continuous(breaks = c(0, 1), labels = c("0", "1"), expand = c(0, 0), limits = c(0, 1)) +
  scale_y_continuous(breaks = c(0, 1), labels = c("0", "1"), expand = c(0, 0), limits = c(0, 1)) +
  labs(title = "Krzywa Lorenza: Inne (G = 0.3398)", x = "Procent populacji", y = "Procent wydatków") +
  theme_lorenz


print(p1)
print(p2)
print(p3)
print(p4)
print(p5)
print(p6)
print(p7)