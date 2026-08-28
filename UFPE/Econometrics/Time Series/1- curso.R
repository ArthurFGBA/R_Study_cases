# Garante mesmo resultado
set.seed(123)
# Tamanho da amostra
n <- 50;
# Inclinação
slope <- 0.5
time <- 1:n
trend <- slope * time
# Erro
e <- rnorm(n, mean = 0, sd = 2)
# Série
y <- trend + e
# Gráfico
plot(y, type = "o", pch = 19)
grid()
# Linha de tendência azul tracejada
lines(trend, col = "blue", lty = 2)

# Processo estocastico estacionário 
set.seed(123)
# Dada Z uma variável estacionária
z = 2 + rnorm(1000,0,2)
plot(z, type="l")
abline(h=2, col="red")
grid()

# Média
mean(z[1:500]); mean(z[501:1000])
# Variância
var(z[1:500]); var(z[501:1000])
# Função de Autocorrelação
par(mfrow=c(1,2))
acf(z[1:500],lag.max = 6)
acf(z[501:1000],lag.max = 6)

#Ruido Branco 
# Resultados reproduzíveis
set.seed(123)
# Resíduo com n = 100, média = 0, e desvio padrão = 2
e <- rnorm(100, 0, 2)
# Série
y = e
# Plot
plot.ts(y, xlab = "n", ylab = "y")
# Grade no gráfico
abline(h = 0, col = "blue")

set.seed(234)
n <- 1000
# Gerar movimentos aleatórios (+1 ou -1)
dat <- sample(c(-1, 1), n, replace = TRUE)
# Calcular o passeio aleatório (soma cumulativa)
y <- cumsum(dat)
# Plotar o passeio aleatório
plot(y, type = "l", main = "Passeio Aleatório",
     xlab = "n", ylab = "y")
# O passeio aleatório é não estacionário

# Ajuste a seed
set.seed(23)
# Criar a série
y = rnorm(100, 0, 2)
# Criar as defasagens
y1 = c(NA, y[-length(y)])
y2 = c(NA, NA, y[-(length(y)-1):-length(y)])
y3 = c(NA, NA, NA, y[-(length(y)-2):-length(y)])
y4 = c(NA, NA, NA, NA, y[-(length(y)-3):-length(y)])
# Criar um data.frame
dat = data.frame(y, y1, y2, y3, y4)
# Criar uma sub-amostra de 5 to 100
dat96 = dat[5:100,]
# Arrendondar para 2 decimais
round(dat96,2)
# Mostrar covariância
round(cor(dat96),2)
# mostrar FAC até 16 defasagens
acf(y,16)

#Simulação AR(1)
set.seed(234); # Fixar valores
# Define variáveis zt com 101 observações
z = numeric(101)
# Cada defasagem perde 1 observação
for(t in 2:101){
  z[t] = 0.2 * z[t-1] + rnorm(1,0,2)}
plot.ts(z, xlab = "n", ylab = "z")
abline(h = 0, col = "blue")

## Ruido branco + tendência determinística
y.wn = rnorm(100,0,4)
dt = 1:100
y.wn.dt = y.wn + dt
plot.ts(y.wn.dt, xlab = "n")
grid()

acf(y.wn.dt,lag.max = 40)
abline(v=29,col="red",lty=2)

# y.wn.dt diferenciada
dy.wn.dt = diff(y.wn.dt)
# plot
plot.ts(y.wn.dt, xlab = "n",col="darkblue", ylim=c(-10,100),
        ylab="")
lines(dy.wn.dt, col="red")
abline(h=0)
legend(5,90, legend=c("y.wn.dt", "dy.wn.dt"),
       lty=c(1,1),col=c("blue","red"),cex=0.8,box.lty=0)

## Deterministic trend model
set.seed(123) ;# fix valus
e = rnorm(100,0,4) ;# noise (e)
dt = 1:100 ;# deterministic trend (dt)
y.dt = dt + e
ts.plot(y.dt, lwd=2, col="blue", main="dt + e")
abline(a=0, b=1); grid()

## Stochastic trend model
set.seed(123) ;# fix valus
e = rnorm(100,0,4) ;# noise (e)
st = cumsum(e) ;# stochastic trend
y.st = st + e
ts.plot(y.st, lwd=2, col="cyan4", main="st + e")
abline(h=0)

### Stochastic trend + deterministic trend model
set.seed(123) ;# fix valus
e = rnorm(100,0,4) ;# noise (e)
st = cumsum(e) ;# stochastic trend
y.st.dt = st + dt + e
ts.plot(y.st.dt, lwd=2, col="blue", main="y.st.dt = dt + st + e")
grid()

##estacionariedade deterministica 
set.seed(12)
e = rnorm(100,0,4) ;# noise (e)
dt = 1:100 ;# deterministic trend (dt)
y.dt = dt + e
## regression on trend
reg1=lm(y.dt~dt) ;# regression of y.dt on td
summary(reg1)
e1=residuals(reg1) ;# residuals
ts.plot(y.dt, lwd=2, col="blue", main="",ylab="")
abline(a=0, b=1); grid()
lines(e1, col="red",lwd=2)
abline(h=0)
legend(1,90,legend=c("White noise + trend","Regression residuals"),col=c("blue","red"),
       lty=c(1,1), cex=0.8,box.lty=0)

#### Identify and remove a stochastic trend
#
set.seed(120)
u = rnorm(100,0,2)
st = cumsum(u) ;# stochastic trend
y.st = 20 + st + e ;# stochastic model (Random Walk)
dy.st = diff(y.st) ;# differencing y.st
#
ts.plot(y.st, lwd=2, col="blue", main="",ylab="",ylim=c(-10,50));grid()
lines(dy.st, col="red",lwd=1)
abline(h=0)
legend(1,50,legend=c("Random Walk","Differenced Series"),col=c("blue","red"),
       lty=c(1,1), lwd=c(2,1),cex=0.8,box.lty=0)

#### Simulate a times series with st + dt and remove dt
#
set.seed(121)
u = rnorm(100,0,4)
st = cumsum(u) ;# stochastic trend
y.st.dt = st + dt + e ;# stochastic model
reg2=lm(y.st.dt~dt)
e2=residuals(reg2)
#
ts.plot(y.st.dt, lwd=2, col="blue", main="",ylab="",ylim=c(-20,100));grid()
lines(e2, col="red",lwd=1)
abline(h=0)
legend(1,90,legend=c("Random Walk + dt","Random Walk"),col=c("blue","red"),
       lty=c(1,1), lwd=c(2,1),cex=0.8,box.lty=0)
## Modelo ARMA
set.seed(123)
y <- 2 + arima.sim(list(ar=c(0.1,0.2), ma=c(0.1)), sd=0.2, n = 100)
plot.ts(y); abline(h=2, col="blue")
acf(y,18);pacf(y,18) # autocorrelation and partial autocorrelation function

# Use packages
install.packages('plotly')
library(plotly)
library(quantmod)
install.packages('Quandl')
library(Quandl)
install.packages('bestglm')
library(bestglm)
library(stats)
library(lmtest)
#
getSymbols("AAPL",src='yahoo') ;#get Apple stocks from yahoo finance
nrow(AAPL) ;# rows number of the data base
head(AAPL) ;# first 6 lines of the full matrix
AAPLC = tail(AAPL[,4], n = 1000) ;# get last 1000 obs of AAPL.close
plot(AAPLC, col="darkblue", lwd=1.5)

# get returns ry = log(y(t)/y(t-1))
RAAPLC = diff(log(AAPLC))
plot(RAAPLC, lwd=1.5)

### Fit ARMA model 1 ###
fit1 <- arima(RAAPLC,order=c(1,0,0))
rfit1 <- residuals(fit1) ;# get residuals of fit1 model
coeftest(fit1) ;# get coefficients
AIC(fit1) ;# get AIC
BIC(fit1) ;# get BIC (SBC)
Box.test(rfit1,lag=5) ;# get BJ test

### Fit ARMA model 2 ###
fit2 <- arima(RAAPLC,order=c(0,0,1))
rfit2 <- residuals(fit2) ;# get residuals of fit1 model
coeftest(fit2) ;# get coefficients
AIC(fit2) ;# get AIC
BIC(fit2) ;# get BIC (SBC)
Box.test(rfit2,lag=1) ;# get BJ test

# Examine the best model using accurancy
# ME: Mean Error, RMSE: Root Mean Squared Error; MAE: Mean Absolute Error
# MPE: Mean Percentage Error; MAPE: Mean Absolute Percentage Error;
# MASE: Mean Absolute Scaled Error; ACF1: Autocorrelation of errors at lag 1.
install.packages('forecast')
library(forecast)
accuracy(fit1)
accuracy(fit2)

# Coinsidering model fit1 is slightly better, we will proceed forecasting
### Previsao ex-ante###
fit1fore <- forecast(fit1,h=8,level = 0.95)
fit1fore
autoplot(fit1fore,xlim=c(900,1008)) ;# plot last 108 observations

#KPSS
# Para reprodutibilidade
set.seed(123)
# Componentes da série temporal
n = 100 # Número de observações
t = 1:n # Tendência determinística
rw = cumsum(rnorm(n)) # Passeio aleatório
e = rnorm(n) # Ruído branco
# Série temporal final (y)
y = rw + 0.05 * t + e
# Plotar a série temporal
plot(y, type = "l", main = "Série Temporal Simulada",
     xlab = "Tempo", ylab = "Valores")
library(tseries)
# Realizar o teste KPSS
kpss_result = kpss.test(y)
print(kpss_result)
