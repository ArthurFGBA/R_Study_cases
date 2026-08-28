#1
install.packages("readxl")
library(readxl)
install.packages("skimr")
library(skimr)
install.packages('tidyverse', 'ggplot2')
library(tidyverse)
library(ggplot2)


dem<-read_xlsx("C:/Users/Arthu/Downloads/data consumo.xlsx")

#curva de demanda
ggplot(dem, aes(x = Consumidor, y = `Preço (R$)`))+
  geom_line(linewidth = 1, linetype = 1)

#regressão linear da demanda
ggplot(dem, aes(x = Consumidor, y = `Preço (R$)`))+
  geom_point()+
  geom_smooth(method= 'lm', color = 'red')+
  labs(tittle = "Demanda e Regressão",
       x = "Consumidor", 
       y = "Preço (R$)")

ggplot(dem, aes(x = Consumidor, y = `Preço (R$)`))+
  geom_line(linewidth = 1, linetype = 1)+
  geom_smooth(method= 'lm', color = 'red')+
  labs(tittle = "Demanda e Regressão",
       x = "Consumidor", 
       y = "Preço (R$)")

#2

#4
install.packages("readxl")
library(readxl)

q1<- read_xlsx("C:/Users/Arthu/Downloads/dados lab mat.xlsx")
q1$`Mês/Ano`<-as.Date(q1$`Mês/Ano`)
str(q1)
#a)
install.packages("skimr")
library(skimr)
skim(q1)


#b)
par(mar = c(4, 4, 2, 1))  # margens menores
hist(q1$A,
     main = "Histograma da 2ª coluna",
     xlab = "Valores", col = "lightblue",
     border = "black")
hist(q1$B,
     main = "Histograma da 3ª coluna",
     xlab = "Valores", col = "red",
     border = "black")
hist(q1$C,
     main = "Histograma da 4ª coluna",
     xlab = "Valores", col = "green",
     border = "black")

boxplot(q1$A,
        main = "Box-Plot da 2ª coluna",
        xlab = "Valores", col = "lightblue",
        border = "black")
boxplot(q1$B,
        main = "Box-Plot da 3ª coluna",
        xlab = "Valores", col = "red",
        border = "black")
boxplot(q1$C,
        main = "Box-Plot da 4ª coluna",
        xlab = "Valores", col = "green",
        border = "black")

boxplot(q1$A, q1$B, q1$C,
        names = c("Supermercado A", "Supermercado B", "Supermercado C"),
        main = "Box-Plot Comparativo dos Supermercados",
        xlab = "Supermercados",
        ylab = "Preços",
        col = c("lightblue", "red", "green"),
        border = "black")

#c)
# devido ao erro de escrita irei adaptar para acumulado até dez/15
ipca_acm<-c()
for (b in 1:length(q1$IPCA)){
a<-1
  for (n in b:length(q1$IPCA)){
    a<-a*(1+q1$IPCA[n])
  }
a<-a

ipca_acm[b]<-a
}
ipca_acm
qdez15<-q1[,1:4]

qdez15$A<-qdez15$A*ipca_acm
qdez15$B<-qdez15$B*ipca_acm
qdez15$C<-qdez15$C*ipca_acm
qdez15

#d)
install.packages("zoo")
library(zoo)

qdez15$Mes_num<-as.numeric(as.yearmon(qdez15$`Mês/Ano`))
dez2016 <- as.numeric(as.yearmon("2016-12"))

# Regressão para supermercado A
modelo_A <- lm(A ~ Mes_num, data = qdez15)
proj_A <- predict(modelo_A, newdata = data.frame(Mes_num = dez2016))

# Regressão para supermercado B
modelo_B <- lm(B ~ Mes_num, data = qdez15)
proj_B <- predict(modelo_B, newdata = data.frame(Mes_num = dez2016))

# Regressão para supermercado C
modelo_C <- lm(C ~ Mes_num, data = qdez15)
proj_C <- predict(modelo_C, newdata = data.frame(Mes_num = dez2016))

cat("Preço projetado em Dez/2016:\n")
cat("Supermercado A:", round(proj_A, 2), "\n")
cat("Supermercado B:", round(proj_B, 2), "\n")
cat("Supermercado C:", round(proj_C, 2), "\n")

#e)
#tendência feita utilizando os preços atualizados para dez/15
install.packages('tidyverse', 'ggplot2')
library(tidyverse)
library(ggplot2)


ggplot(qdez15, aes(x = `Mês/Ano`, y = A)) +
  geom_point(shape = 21, fill = "white", color = "#222631", size = 3,
             stroke = 0.5) +
  geom_smooth(method = "lm", color = "#aa3f3b", se = FALSE) +
  scale_x_date(date_labels = "%b/%y", date_breaks = "1 month") +
  labs(title = "Tendencia modelo Mercado A",
       x = "data",
       y = "Preço") +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line = element_line(color = "black"))

ggplot(qdez15, aes(x = `Mês/Ano`, y = B)) +
  geom_point(shape = 21, fill = "white", color = "#222631", size = 3,
             stroke = 0.5) +
  geom_smooth(method = "lm", color = "#aa3f3b", se = FALSE) +
  scale_x_date(date_labels = "%b/%y", date_breaks = "1 month") +
  labs(title = "Tendencia modelo Mercado B",
       x = "data",
       y = "Preço") +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line = element_line(color = "black"))

ggplot(qdez15, aes(x = `Mês/Ano`, y = C)) +
  geom_point(shape = 21, fill = "white", color = "#222631", size = 3,
             stroke = 0.5) +
  geom_smooth(method = "lm", color = "#aa3f3b", se = FALSE) +
  scale_x_date(date_labels = "%b/%y", date_breaks = "1 month") +
  labs(title = "Tendencia modelo Mercado C",
       x = "data",
       y = "Preço") +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line = element_line(color = "black"))

#5
# parametros a; b; c; d
#curva 1 - 3 -4 2 -90 1500
#curva 2 - 3 -5 2 -100 1200
#curva 3 - 3 -10 2 -150 1300

#6 para uma função e^x
taylor_exp <- function(x, n=100){
  r <- 0 
  for (n in 0:(n-1)){
    r<- r+(x^n)/factorial(n)
  }
  return(r)
}

taylor_exp(2.5)
