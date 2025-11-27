#Pacotes utilizados
library(tidyverse)
library(urca)
library(forecast)
library(readxl)
library(vars)
library(tsDyn)
library(tseries)
library(highcharter)

#Diretorio de trabalho
setwd("~/Transmissao de precos")

#Base de dados
df <- read_excel("milho_suino_longa.xlsx")
#View(df)

#Definindo as variaveis
data <- df$data[c(-1,-2,-3,-4,-5,-6,-7)]
suino <- ts(log(df$suino_int_d[c(-1,-2,-3,-4,-5,-6,-7)]))
racao <- ts(log(df$racao_d[c(-1,-2,-3,-4,-5,-6,-7)]))
preco_int <- ts(log(df$preco_int_d[c(-1,-2,-3,-4,-5,-6,-7)]))
export <- ts(log(df$export_d[c(-1,-2,-3,-4,-5,-6,-7)]))
volume <- ts(log(df$`Quilograma liquido (kg)`[c(-1,-2,-3,-4,-5,-6,-7)]))

#Precos em fc do volume exportado
lm(suino ~ volume)
lm(export ~ volume)

lm(diff(suino) ~ diff(volume))
lm(diff(export) ~ diff(volume))

# Estatisticas descritivas #

#Suino
mean(df$suino_int_d[c(-1,-2,-3,-4,-5,-6,-7)])
min(df$suino_int_d[c(-1,-2,-3,-4,-5,-6,-7)])
max(df$suino_int_d[c(-1,-2,-3,-4,-5,-6,-7)])
sd(df$suino_int_d[c(-1,-2,-3,-4,-5,-6,-7)])/mean(df$suino_int_d[c(-1,-2,-3,-4,-5,-6,-7)])

#Racao
mean(df$racao_d[c(-1,-2,-3,-4,-5,-6,-7)])
min(df$racao_d[c(-1,-2,-3,-4,-5,-6,-7)])
max(df$racao_d[c(-1,-2,-3,-4,-5,-6,-7)])
sd(df$racao_d[c(-1,-2,-3,-4,-5,-6,-7)])/mean(df$racao_d[c(-1,-2,-3,-4,-5,-6,-7)])

#Export
mean(df$export_d[c(-1,-2,-3,-4,-5,-6,-7)])
min(df$export_d[c(-1,-2,-3,-4,-5,-6,-7)])
max(df$export_d[c(-1,-2,-3,-4,-5,-6,-7)])
sd(df$export_d[c(-1,-2,-3,-4,-5,-6,-7)])/mean(df$export_d[c(-1,-2,-3,-4,-5,-6,-7)])

#Grafico das series
highchart() %>%
  hc_add_series(log(df$suino_int_d[c(-1,-2,-3,-4,-5,-6,-7)]), type = "line", name = "Suino", 
                color = "orange") %>% 
  hc_add_series(log(df$racao_d[c(-1,-2,-3,-4,-5,-6,-7)]), type = "line", name = "Ração") %>%
  hc_add_series(log(df$export_d[c(-1,-2,-3,-4,-5,-6,-7)]), type = "line", name = "Export")

ggplot() +
  geom_line(aes(x = data, y = suino), color = "blue") +
  geom_line(aes(x = data, y = racao), color = "red") +
  geom_line(aes(x = data, y = export), color = "green")


# Ordem de integracao das series #

#FAC e correlograma
acf(suino)
acf(racao)
acf(export)

#Teste DF

#Caso 1:
summary(lm(diff(df$suino_int_d) ~ -1 + lag(df$suino_int_d,1)[-1]))
summary(lm(diff(df$racao_d) ~ -1 + lag(df$racao_d,1)[-1]))
summary(lm(diff(df$export_d) ~ -1 + lag(df$export_d,1)[-1]))

#Caso 2:
summary(lm(diff(df$suino_int_d) ~ lag(df$suino_int_d,1)[-1]))
summary(lm(diff(df$racao_d) ~ lag(df$racao_d,1)[-1]))
summary(lm(diff(df$export_d) ~ lag(df$export_d,1)[-1]))

#Caso 3:
adf.test(log(df$suino_int_d[c(-1,-2,-3,-4,-5,-6,-7)]), k = 0)
adf.test(log(df$racao_d[c(-1,-2,-3,-4,-5,-6,-7)]), k = 0)
adf.test(log(df$export_d[c(-1,-2,-3,-4,-5,-6,-7)]), k = 0)

#Teste ADF

#Caso 1:
summary(lm(diff(df$suino_int_d) ~ -1 + lag(df$suino_int_d,1)[-1] + lag(diff(df$suino_int_d),1)))
summary(lm(diff(df$racao_d) ~ -1 + lag(df$racao_d,1)[-1] + lag(diff(df$racao_d),1)))
summary(lm(diff(df$export_d) ~ -1 + lag(df$export_d,1)[-1] + lag(diff(df$export_d),1)))

#Caso 2:
summary(lm(diff(df$suino_int_d) ~ lag(df$suino_int_d,1)[-1] + lag(diff(df$suino_int_d),1)))
summary(lm(diff(df$racao_d) ~ lag(df$racao_d,1)[-1] + lag(diff(df$racao_d),1)))
summary(lm(diff(df$export_d) ~ lag(df$export_d,1)[-1] + lag(diff(df$export_d),1)))

#Caso 3:
adf.test(log(df$suino_int_d[c(-1,-2,-3,-4,-5,-6,-7)]), k = 1)
adf.test(log(df$racao_d[c(-1,-2,-3,-4,-5,-6,-7)]), k = 1)
adf.test(log(df$export_d[c(-1,-2,-3,-4,-5,-6,-7)]), k = 1)

# Resultados: #
#Suino -> Estacionaria
#Racao -> Nao-estacionaria
#Export -> Estacionaria

#Teste para a primeira diferenca

#Teste DF
adf.test(diff(log(df$racao_d[c(-1,-2,-3,-4,-5,-6,-7)])), k = 0)
adf.test(diff(log(df$export_d[c(-1,-2,-3,-4,-5,-6,-7)])), k = 0)

#Teste ADF
adf.test(diff(log(df$racao_d[c(-1,-2,-3,-4,-5,-6,-7)])), k = 1)
adf.test(diff(log(df$export_d[c(-1,-2,-3,-4,-5,-6,-7)])), k = 1)

#Resultado final:
#Suino -> I(0)
#Racao -> I(1)
#Preco_int -> I(1)

## MODELAGEM VEC ##

#Juntando as series em um vetor
data <- cbind(suino, racao, export)
data <- ts(data)

#Verificar o tamanho da defasagem temporal (p) pelos criterios AIC e BIC
?VARselect
VARselect(data, lag.max = 12)
VARselect(data)$selection
#pelos criterios, escolhe-se p = 2. Porem, sera utilizado p = 3 por conta da autocorrelacao

#Teste de cointegracao de Johanssen - traco
teste_jo <- ca.jo(data, type = "trace", K = 3)
summary(teste_jo) #Pelo teste do traco, existe 1 vetor de correcao de erro

#Construindo o VECM
?VECM
mvec <- VECM(data, lag = 3, r = 1, include = c("const"), estim = ("2OLS"), 
             LRinclude = c("const"))
summary(mvec)

#Transformando o VECM em VAR em niveis para testar o modelo
?vec2var
mvar <- vec2var(teste_jo, r = 2)
summary(mvar)

#Teste de autocorrelacao
?serial.test
serial.test(mvar, lags.bg = 1, type = "BG") #ausencia de autocorrelacao (alpha = 5%)

#Condicao de estacionariedade
roots(VAR(data, lag.max = 3)) #Raizes fora do circulo unitario

#Funcao de impulso-resposta
?irf
plot(irf(mvar, impulse = "suino", response = "suino", n.ahead = 24))
plot(irf(mvar, impulse = "racao", response = "suino", n.ahead = 24))
plot(irf(mvar, impulse = "export", response = "suino", n.ahead = 24))

#Teste de causalidade
?grangertest
grangertest(suino[-1] ~ diff(racao))
grangertest(suino[-1] ~ diff(export))
grangertest(diff(racao) ~ suino[-1])
grangertest(diff(racao) ~ diff(export))
grangertest(diff(export) ~ suino[-1])
grangertest(diff(export) ~ diff(racao))

#Teste de causalidade conjunta
?causality
data2 <- cbind(suino[-1], diff(racao), diff(export))
mvar2 <- VAR(data2, p = 2)
mvar2
causality(mvar2, cause = c("diff.racao.", "diff.export."))

#Decomposiao da variancia dos erros de previsao
?fevd
fevd(mvar, n.ahead = 24)
plot(fevd(mvar, n.ahead = 24))
