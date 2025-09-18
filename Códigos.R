library(tidyverse)
library(tsibble)
library(fpp3)
library(fable.prophet)
library(fable)
library(gridExtra)
library(forecast)
library(waveslim)

#Ajuste dos Dados
dados <- read_csv("DadosCrimesUnidos.csv")
dados <- dados[,-1]
dados$Data <- my(dados$Data)
dados$value <- as.numeric(dados$value)
dados_acidentes <- (dados %>% filter(Variavel == "HOMICÍDIO CULPOSO POR ACIDENTE DE TRÂNSITO"))[,c(1,3)]
dados_acidentes$Data <- yearmonth(dados_acidentes$Data)

dados_acidentes$value <- dados_acidentes$value/c(
  rep(c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31,
        31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31,
        31, 29, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31,
        31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31), 5), 
  c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31,
    31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31,
    31, 29, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31))
dados_acidentes <- as_tsibble(dados_acidentes)

colnames(dados_acidentes) <- c("Data", "Valor")


## Análise Exploratória da Série

# Gráfico Linhas - Série
dados_acidentes %>% ggplot() +
  geom_line(aes(x = Data, y = Valor), color = "blue") +
  labs(title = "Média Diária de Homicídios Culposos por Acidente de Trânsito Por Mês",
       x = "Data", y = "Valor") +
  theme_minimal()

#Autocorrelação
dados_acidentes %>% ACF(Valor) %>% autoplot() + 
  labs(title = "Autocorrelação da Série Temporal", y = "Autocorrelação", x = "lag") +
  theme_minimal()
dados_acidentes %>% PACF(Valor) %>% autoplot() + 
  labs(title = "Autocorrelação Parcial da Série Temporal", x = "lag", y = "Autocorrelação Parcial") +
  theme_minimal()

#Sazonal
tendencia <- (dados_acidentes %>% model(classical_decomposition(Valor, "additive")) %>% 
                components())$trend
tendencia <- ifelse(is.na(tendencia), 0, tendencia)
dados_acidentes %>% mutate(sem_tendencia = Valor - tendencia) |> 
  gg_season(sem_tendencia, labels = "both") + 
  labs(title = "Sazonalidade - Média Diária de Homicídios Culposos por Acidente de Trânsito Por Mês",
       y = "Valor") +
  ylim(-3.5, 4) +
  theme_minimal()

#Decomposição
componentes <- dados_acidentes %>% 
  model(classical_decomposition(Valor, "additive")) %>% 
  components()

dados_plot <- componentes %>% 
  select(Data, Valor, trend, seasonal, random) %>% 
  rename(Original = Valor,
         Tendência = trend,
         Sazonalidade = seasonal,
         `Erro Aleatório` = random) %>%
  pivot_longer(cols = -Data, 
               names_to = "Componente", 
               values_to = "Valor") %>% 
  mutate(Componente = factor(Componente,
                             levels = c("Original", "Tendência", "Sazonalidade", "Erro Aleatório")))

ggplot(dados_plot, aes(x = Data, y = Valor, color = Componente)) +
  geom_line() +
  scale_color_manual(values = c(
    "Original" = "steelblue",
    "Tendência" = "red",
    "Sazonalidade" = "darkgreen",
    "Erro Aleatório" = "purple"
  )) +
  facet_wrap(~Componente, 
             ncol = 1,
             scales = "free_y",
             strip.position = "right",
             labeller = label_wrap_gen(width = 10)) +
  labs(title = "Decomposição Clássica - Série Temporal",
       subtitle = "Componentes: Original, Tendência, Sazonalidade e Erro Aleatório",
       x = "Data",
       y = "Valor") +
  theme_minimal()

###
#Gráfico de linhas com previsão
grafico_previsoes <- function(previsoes, nome_modelo){
ggplot() +
geom_line(data = dados_acidentes, aes(x = Data, y = Valor), color = "blue") + 
  geom_line(data = previsoes, aes(x = Data, y = `.mean`), color = "red") +   
  labs(title = paste0("Modelo ", nome_modelo, "- Previsão da Média Mensal de Homicídios Culposos por Acidente de Trânsito"),
       x = "Tempo", 
       y = "Quantidade") +
  theme_minimal()
}

#Gráfico da série temporal dos resíduos
grafico_residuos <- function(residuos){
ggplot(residuos, aes(x = Data, y = .resid)) +
  geom_line() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_point( size = 1) +  
  labs( x = "Data", y = "Resíduo de Inovação") +
  theme_minimal()
} 

#Histograma dos resíduos
histograma_residuos <- function(residuos){
ggplot(residuos, aes(x=.resid))+ 
  geom_histogram(bins = 25, fill = "blue", color = "black", alpha = 0.5)+
  labs(x = "Resíduo", y = "Frequência")+
  theme_minimal()
}

#ACF dos resíduos 
acf_residuos <- function(residuos){
residuos %>% ACF(.resid) %>% autoplot() + 
  labs( x = "lag", y = "Autocorrelação (Resíduos)", title = "ACF Resíduos") +
  theme_minimal()
}

#ACF dos resíduos ao quadrado
acf_residuos_quad <- function(residuos){
  residuos %>% ACF(.resid^2) %>% autoplot() + 
    labs( x = "lag", y = "Autocorrelação (Resíduos)", title = "ACF Resíduos^2") +
    theme_minimal()
}

#grid
grid_residuos <- function(residuos){
  g1 <- grafico_residuos(residuos)
  g2 <- histograma_residuos(residuos)
  g3 <- acf_residuos(residuos)
  g4 <- acf_residuos_quad(residuos)
  grid.arrange(g1, g2, g3, g4, nrow = 2, ncol = 2)
}

## Modelos Ingênuos

# Modelo Média
modelo_media <- dados_acidentes %>% model(MEAN(Valor))
previsoes_media <- modelo_media %>% forecast(h=12)
residuos_media <- augment(modelo_media)

grafico_previsoes(previsoes_media, "Média")
grid_residuos(residuos_media)

# Modelo Naive
modelo_naive <- dados_acidentes %>% model(NAIVE(Valor))
previsoes_naive <- modelo_naive %>% forecast(h = 12)
residuos_naive <- augment(modelo_naive)

grafico_previsoes(previsoes_naive, "Naive")
grid_residuos(na.omit(residuos_naive))

# Modelo Snaive
modelo_snaive <- dados_acidentes %>% model(SNAIVE(Valor))
previsoes_snaive <- modelo_snaive %>% forecast(h=12)
residuos_snaive <- augment(modelo_snaive)
residuos_snaive <- na.omit(residuos_snaive)

grafico_previsoes(previsoes_snaive, "Snaive")
grid_residuos(residuos_snaive)

# Modelo Drift 
modelo_drift <- dados_acidentes %>% model(RW(Valor ~ drift()))
previsoes_drift <- modelo_drift %>% forecast(h=12)
residuos_drift <- augment(modelo_drift)

grafico_previsoes(previsoes_drift, "Drift")
grid_residuos(residuos_drift)

# Modelo Prophet
modelo_prophet <- dados_acidentes %>% 
  model(prophet(Valor ~ season(period = 12, order = 26, type = "additive")))
previsoes_prophet <- modelo_prophet %>% forecast(h = 12)
residuos_prophet <- augment(modelo_prophet)

grafico_previsoes(previsoes_prophet, "Prophet")
grid_residuos(residuos_prophet)

# Modelo de Regressão Linear Simples
modelo_regressao <- dados_acidentes %>% model(TSLM(Valor ~ trend() + 
                                                     I(trend()^2) + 
                                                     I(trend()^3) ))
report(modelo_regressao)
previsoes_regressao <- modelo_regressao %>% forecast(h=12)
residuos_regressao <- augment(modelo_regressao)

grafico_previsoes(previsoes_regressao, "Regressão")
grid_residuos(residuos_regressao)

# Modelo de Decaimento Exponencial
modelo_ses <- dados_acidentes %>% model(ETS(Valor ~ error("A") + trend("N") + season("N")))
previsoes_decaimento <- modelo_ses %>% forecast(h=12)
residuos_decaimento <- augment(modelo_ses)

grafico_previsoes(previsoes_decaimento, "Decaimento")
grid_residuos(residuos_decaimento)

# Modelo de Holt 
modelo_holt <- dados_acidentes %>% model(ETS(Valor ~ error("A") + trend("A") + season("N")))
residuos_holt <- augment(modelo_holt)
previsoes_holt <- modelo_holt %>% forecast(h=12)

grafico_previsoes(previsoes_holt, "Holt")
grid_residuos(residuos_holt)

# Modelo de Holt Winters
modelo_holt_winters <- dados_acidentes %>% model(ETS(Valor ~ error("A") + trend("A") + season("A")))
previsoes_holt_winters <- modelo_holt_winters %>% forecast(h = 12)
residuos_holt_winters <- augment(modelo_holt_winters)

grafico_previsoes(previsoes_holt_winters, "Holt Winters")
grid_residuos(residuos_holt_winters)

## Modelos AR, MA, ARMA

# AR(2) 
modelo_AR2 <- dados_acidentes %>% model(ARIMA(Valor ~ pdq(2,0,0) + PDQ(0,0,0) + 1))
previsoes_AR2 <- modelo_AR2 %>% forecast(h=12)
residuos_AR2 <- augment(modelo_AR2)

grafico_previsoes(previsoes_AR2, "AR(2)")
grid_residuos(residuos_AR2)

# AR(3)
modelo_AR3 <- dados_acidentes %>% model(ARIMA(Valor ~ pdq(3,0,0) + PDQ(0,0,0) + 1))
previsoes_AR3 <- modelo_AR3 %>% forecast(h=12)
residuos_AR3 <- augment(modelo_AR3)

grafico_previsoes(previsoes_AR3, "AR(3)")
grid_residuos(residuos_AR3)

# MA(2)
modelo_MA2 <- dados_acidentes %>% model(ARIMA(Valor ~ pdq(0,0,2) + PDQ(0,0,0) + 1))
previsoes_MA2 <- modelo_MA2 %>% forecast(h=12)
residuos_MA2 <- augment(modelo_MA2)

grafico_previsoes(previsoes_MA2, "MA(2)")
grid_residuos(residuos_MA2)

# MA(3)
modelo_MA3 <- dados_acidentes %>% model(ARIMA(Valor ~ pdq(0,0,3) + PDQ(0,0,0) + 1))
previsoes_MA3 <- modelo_MA3 %>% forecast(h=12)
residuos_MA3 <- augment(modelo_MA3)

grafico_previsoes(previsoes_MA3, "MA(3)")
grid_residuos(residuos_MA3)

# ARMA(1,1)
modelo_ARMA11 <- dados_acidentes %>% model(ARIMA(Valor ~ pdq(1,0,1) + PDQ(0,0,0) + 1))
previsoes_ARMA11 <- modelo_ARMA11 %>% forecast(h=12)
residuos_ARMA11 <- augment(modelo_ARMA11)

grafico_previsoes(previsoes_ARMA11, "ARMA(1,1)")
grid_residuos(residuos_ARMA11)

# ARMA(1, 2)
modelo_ARMA12 <- dados_acidentes %>% model(ARIMA(Valor ~ pdq(1,0,2) + PDQ(0,0,0) + 1))
previsoes_ARMA12 <- modelo_ARMA12 %>% forecast(h=12)
residuos_ARMA12 <- augment(modelo_ARMA12)

grafico_previsoes(previsoes_ARMA12, "ARMA(1,2)")
grid_residuos(residuos_ARMA12)

# ARMA(2, 1)
modelo_ARMA21 <- dados_acidentes %>% model(ARIMA(Valor ~ pdq(2,0,1) + PDQ(0,0,0) + 1))
previsoes_ARMA21 <- modelo_ARMA21 %>% forecast(h=12)
residuos_ARMA21 <- augment(modelo_ARMA21)

grafico_previsoes(previsoes_ARMA21, "ARMA(2,1)")
grid_residuos(residuos_ARMA21)

# ARMA(2,2)
modelo_ARMA22 <- dados_acidentes %>% model(ARIMA(Valor ~ pdq(2,0,2) + PDQ(0,0,0) + 1))
previsoes_ARMA22 <- modelo_ARMA22 %>% forecast(h=12)
residuos_ARMA22 <- augment(modelo_ARMA22)

grafico_previsoes(previsoes_ARMA22, "ARMA(2,2)")
grid_residuos(residuos_ARMA22)

### Modelos ARIMA

#ARIMA(0,1,1)
modelo_ARIMA011 <- dados_acidentes %>% model(ARIMA(Valor ~ pdq(0,1,1) + PDQ(0,0,0) + 1))
previsoes_ARIMA011 <- modelo_ARIMA011 %>% forecast(h=12)
residuos_ARIMA011 <- augment(modelo_ARIMA011)

grafico_previsoes(previsoes_ARIMA011, "ARIMA(0,1,1)")
grid_residuos(residuos_ARIMA011)

#ARIMA(1,1,1)
modelo_ARIMA111 <- dados_acidentes %>% model(ARIMA(Valor ~ pdq(1,1,1) + PDQ(0,0,0) + 1))
previsoes_ARIMA111 <- modelo_ARIMA111 %>% forecast(h=12)
residuos_ARIMA111 <- augment(modelo_ARIMA111)

grafico_previsoes(previsoes_ARIMA111, "ARIMA(1,1,1)")
grid_residuos(residuos_ARIMA111)

#ARIMA(1,1,2)
modelo_ARIMA112 <- dados_acidentes %>% model(ARIMA(Valor ~ pdq(1,1,2) + PDQ(0,0,0) + 1))
previsoes_ARIMA112 <- modelo_ARIMA112 %>% forecast(h=12)
residuos_ARIMA112 <- augment(modelo_ARIMA112)

grafico_previsoes(previsoes_ARIMA112, "ARIMA(1,1,2)")
grid_residuos(residuos_ARIMA112)

#ARIMA(1,1,3)
modelo_ARIMA113 <- dados_acidentes %>% model(ARIMA(Valor ~ pdq(1,1,3) + PDQ(0,0,0) + 1))
previsoes_ARIMA113 <- modelo_ARIMA113 %>% forecast(h=12)
residuos_ARIMA113 <- augment(modelo_ARIMA113)

grafico_previsoes(previsoes_ARIMA113, "ARIMA(1,1,3)")
grid_residuos(residuos_ARIMA113)

#ARIMA(2,1,1)
modelo_ARIMA211 <- dados_acidentes %>% model(ARIMA(Valor ~ pdq(2,1,1) + PDQ(0,0,0) + 1))
previsoes_ARIMA211 <- modelo_ARIMA211 %>% forecast(h=12)
residuos_ARIMA211 <- augment(modelo_ARIMA211)

grafico_previsoes(previsoes_ARIMA211, "ARIMA(2,1,1)")
grid_residuos(residuos_ARIMA211)

#ARIMA(2,1,2)
modelo_ARIMA212 <- dados_acidentes %>% model(ARIMA(Valor ~ pdq(2,1,2) + PDQ(0,0,0) + 1))
previsoes_ARIMA212 <- modelo_ARIMA212 %>% forecast(h=12)
residuos_ARIMA212 <- augment(modelo_ARIMA212)

grafico_previsoes(previsoes_ARIMA212, "ARIMA(2,1,2)")
grid_residuos(residuos_ARIMA212)

### Modelos SARIMA

#SARIMA(1,1,3)(0,0,2)
modelo_SARIMA_113_002 <- dados_acidentes %>% model(ARIMA(Valor ~ pdq(1,1,3) + PDQ(0,0,2) + 1))
previsoes_SARIMA_113_002 <- modelo_SARIMA_113_002 %>% forecast(h=12)
residuos_SARIMA_113_002 <- augment(modelo_SARIMA_113_002)

grafico_previsoes(previsoes_SARIMA_113_002, "SARIMA_113_002")
grid_residuos(residuos_SARIMA_113_002)

#SARIMA(1,1,3)(2,0,0)
modelo_SARIMA_113_200 <- dados_acidentes %>% model(ARIMA(Valor ~ pdq(1,1,3) + PDQ(2,0,0) + 1))
previsoes_SARIMA_113_200 <- modelo_SARIMA_113_200 %>% forecast(h=12)
residuos_SARIMA_113_200 <- augment(modelo_SARIMA_113_200)

grafico_previsoes(previsoes_SARIMA_113_200, "SARIMA_113_200")
grid_residuos(residuos_SARIMA_113_200)

#SARIMA(1,1,3)(3,0,0)
modelo_SARIMA_113_300 <- dados_acidentes %>% model(ARIMA(Valor ~ pdq(1,1,3) + PDQ(3,0,0) + 1))
previsoes_SARIMA_113_300 <- modelo_SARIMA_113_300 %>% forecast(h=12)
residuos_SARIMA_113_300 <- augment(modelo_SARIMA_113_200)

grafico_previsoes(previsoes_SARIMA_113_300, "SARIMA_113_300")
grid_residuos(residuos_SARIMA_113_300)

### Rede Neural

# Rede Neural 
rede_neural <- dados_acidentes %>% model("Rede Neural" = NNETAR(Valor))
previsoes_rede_neural <- rede_neural %>% forecast(h=12)
residuos_rede_neural <- augment(rede_neural)

grafico_previsoes(previsoes_rede_neural, "Rede Neural")
grid_residuos(residuos_rede_neural)

### Wavelets MODWT-SARIMA

decomposicao <- modwt(dados_acidentes$Valor, n.levels = 3, wf = "haar")
decomposicao_wavelets <- data.frame("Data" = dados_acidentes$Data,
                                    "d1" = decomposicao$d1,
                                    "d2" = decomposicao$d2,
                                    "d3" = decomposicao$d3,
                                    "s3" = decomposicao$s3)

decomposicao_wavelets %>% pivot_longer(2:5, names_to = "nivel", values_to = "valor") %>% 
  ggplot() +
  geom_line(aes(x = Data, y = valor, color = nivel)) +
  facet_grid(nivel ~ ., scales = "free_y") + 
  theme_minimal()

decomposicao_wavelets <-  as_tsibble(decomposicao_wavelets)

#Modelo d1
modelo_d1 <- decomposicao_wavelets %>% model(ARIMA(d1 ~ pdq(2,0,1) + PDQ(1,0,1) + 1))
residuos_modelo_d1 <- augment(modelo_d1)

grid_residuos(residuos_modelo_d1)

#Modelo d2
modelo_d2 <- decomposicao_wavelets %>% model(ARIMA(d2 ~ pdq(7,0,0) + PDQ(1,0,1) + 1))
residuos_modelo_d2 <- augment(modelo_d2)

grid_residuos(residuos_modelo_d2)

#Modelo d3 
modelo_d3 <- decomposicao_wavelets %>% model(ARIMA(d3 ~ pdq(0,0,7) + PDQ(1,0,1) + 1))
residuos_modelo_d3 <- augment(modelo_d3)

grid_residuos(residuos_modelo_d3)

#Modelo s3
modelo_s3 <- decomposicao_wavelets %>% model(ARIMA(s3 ~ pdq(3,0,7) + PDQ(1,0,1) + 1))
residuos_modelo_s3 <- augment(modelo_s3)

grid_residuos(residuos_modelo_s3)

#Ajuste global
reconstrucao <- augment(modelo_d1)$.fitted + augment(modelo_d2)$.fitted +
  augment(modelo_d3)$.fitted + augment(modelo_s3)$.fitted

residuos_MODWT_SARIMA <- data.frame("Data" = dados_acidentes$Data,".model" = "MODWT_SARIMA", ".resid" = (dados_acidentes$Valor - reconstrucao))
residuos_MODWT_SARIMA <- as_tsibble(residuos_MODWT_SARIMA)

grid_residuos(residuos_MODWT_SARIMA)


### Rolling Window

#Tabelas dos Modelos Ingênuo

Previsoes_Modelos_Ingenuos <- matrix(NA, nrow = 168, ncol = 9)
for (i in 0:167) {
  Previsoes_Modelos_Ingenuos[i+1,] <- (dados_acidentes[(1+i):(108+i),] %>% 
                                         model("Media" = MEAN(Valor),
                                               "Naive" = NAIVE(Valor),
                                               "Snaive" = SNAIVE(Valor),
                                               "Drift" = RW(Valor ~ drift()),
                                               "Prophet" = prophet(Valor ~ season(period = 12, order = 26, type = "additive")),
                                               "Regressão" = TSLM(Valor ~ trend() + 
                                                                    I(trend()^2) + 
                                                                    I(trend()^3) ),
                                               "Decaimento EXP" = ETS(Valor ~ error("A") + trend("N") + season("N")),
                                               "Holt" = ETS(Valor ~ error("A") + trend("A") + season("N")),
                                               "Holt Winters" = ETS(Valor ~ error("A") + trend("A") + season("A"))
                                         ) %>% 
                                         forecast(h = 1))$.mean
}
colnames(Previsoes_Modelos_Ingenuos) <- c("Media", "Naive", "Snaive", "Drift", "Prophet", 
                                          "Regressão", "Decaimento EXP", "Holt", "Holt Winters")
accuracy(Previsoes_Modelos_Ingenuos[,1], dados_acidentes$Valor[109:276])
Metricas_Modelos_Ingenuos <- apply(Previsoes_Modelos_Ingenuos, 2, 
                                   function(x) accuracy(x, dados_acidentes$Valor[109:276]))
rownames(Metricas_Modelos_Ingenuos) <- c("ME", "RMSE", "MAE", "MPE", "MAPE")
Metricas_Modelos_Ingenuos

# Tabela dos Modelos ARMA
Previsoes_Modelos_ARMA <- matrix(NA, nrow = 168, ncol = 8)
for (i in 0:167) {
  Previsoes_Modelos_ARMA[i+1,] <- (dados_acidentes[(1+i):(108+i),] %>% model("AR(2)" = ARIMA(Valor ~ pdq(2,0,0) + PDQ(0,0,0) + 1),
                                                                             "AR(3)" = ARIMA(Valor ~ pdq(3,0,0) + PDQ(0,0,0) + 1),
                                                                             "MA(2)" = ARIMA(Valor ~ pdq(0,0,2) + PDQ(0,0,0) + 1),
                                                                             "MA(3)" = ARIMA(Valor ~ pdq(0,0,3) + PDQ(0,0,0) + 1),
                                                                             "ARMA(1,1)" = ARIMA(Valor ~ pdq(1,0,1) + PDQ(0,0,0) + 1),
                                                                             "ARMA(1,2)" = ARIMA(Valor ~ pdq(1,0,2) + PDQ(0,0,0) + 1),
                                                                             "ARMA(2,1)" = ARIMA(Valor ~ pdq(2,0,1) + PDQ(0,0,0) + 1),
                                                                             "ARMA(2,2)" = ARIMA(Valor ~ pdq(2,0,2) + PDQ(0,0,0) + 1) 
  ) %>% 
    forecast(h = 1))$.mean
}
colnames(Previsoes_Modelos_ARMA) <- c("AR(2)", "AR(3)", "MA(2)", "MA(3)", "ARMA(1,1)",
                                      "ARMA(1,2)", "ARMA(2,1)", "ARMA(2,2)")
Metricas_Modelos_ARMA <- apply(Previsoes_Modelos_ARMA, 2, 
                               function(x) accuracy(x, dados_acidentes$Valor[109:276]))
rownames(Metricas_Modelos_ARMA) <- c("ME", "RMSE", "MAE", "MPE", "MAPE")
Metricas_Modelos_ARMA

# Tabela dos ModelosARIMA
Previsoes_Modelos_ARIMA <- matrix(NA, nrow = 168, ncol = 7)
for (i in 0:167) {
  Previsoes_Modelos_ARIMA[i+1,] <- (dados_acidentes[(1+i):(108+i),] %>% model("ARIMA(1,1,0)" = ARIMA(Valor ~ pdq(1,1,0) + PDQ(0,0,0) + 1),
                                                                              "ARIMA(0,1,1)" = ARIMA(Valor ~ pdq(0,1,1) + PDQ(0,0,0) + 1),
                                                                              "ARIMA(1,1,1)" = ARIMA(Valor ~ pdq(1,1,1) + PDQ(0,0,0) + 1),
                                                                              "ARIMA(1,1,2)" = ARIMA(Valor ~ pdq(1,1,2) + PDQ(0,0,0) + 1),
                                                                              "ARIMA(1,1,3)" = ARIMA(Valor ~ pdq(1,1,3) + PDQ(0,0,0) + 1),
                                                                              "ARIMA(2,1,1)" = ARIMA(Valor ~ pdq(2,1,1) + PDQ(0,0,0) + 1),
                                                                              "ARIMA(2,1,2)" = ARIMA(Valor ~ pdq(2,1,2) + PDQ(0,0,0) + 1)
  ) %>% 
    forecast(h = 1))$.mean
}
colnames(Previsoes_Modelos_ARIMA) <- c("ARIMA(1,1,0)", "ARIMA(0,1,1)", "ARIMA(1,1,1)", 
                                       "ARIMA(1,1,2)", "ARIMA(1,1,3)", "ARIMA(2,1,1)", 
                                       "ARIMA(2,1,2)")
Metricas_modelos_ARIMA <- apply(Previsoes_Modelos_ARIMA, 2, 
                                function(x) accuracy(x, dados_acidentes$Valor[109:276]))
rownames(Metricas_modelos_ARIMA) <- c("ME", "RMSE", "MAE", "MPE", "MAPE")
Metricas_modelos_ARIMA

#SARIMA
Previsoes_Modelos_SARIMA <- matrix(NA, nrow = 168, ncol = 3)
for (i in 0:167) {
  Previsoes_Modelos_SARIMA[i+1,] <- (dados_acidentes[(1+i):(108+i),] %>% model("SARIMA(1,1,3)(0,0,2)" = ARIMA(Valor ~ pdq(1,1,3) + PDQ(0,0,2) + 1),
                                                                               "SARIMA(1,1,3)(2,0,0)" = ARIMA(Valor ~ pdq(1,1,3) + PDQ(2,0,0) + 1),
                                                                               "SARIMA(1,1,3)(3,0,0)" = ARIMA(Valor ~ pdq(1,1,3) + PDQ(3,0,0) + 1)
  ) %>% 
    forecast(h = 1))$.mean
}
colnames(Previsoes_Modelos_SARIMA) <- c("SARIMA(1,1,3)(0,0,2)", "SARIMA(1,1,3)(2,0,0)",
                                        "SARIMA(1,1,3)(3,0,0)")
Metricas_modelos_SARIMA <- apply(Previsoes_Modelos_SARIMA, 2, 
                                 function(x) accuracy(x, dados_acidentes$Valor[109:276]))
rownames(Metricas_modelos_SARIMA) <- c("ME", "RMSE", "MAE", "MPE", "MAPE")
Metricas_modelos_SARIMA

# Tabela Rede Neural

Previsoes_Modelos_Redeneural <- matrix(NA, nrow = 168, ncol = 1)
for (i in 0:167) {
  Previsoes_Modelos_Redeneural[i+1,] <- (dados_acidentes[(1+i):(108+i),] %>% model("Rede Neural" = NNETAR(Valor)
  ) %>% 
    forecast(h = 1))$.mean
}
colnames(Previsoes_Modelos_Redeneural) <- c("Rede Neural")
Metricas_modelos_redeneural <- apply(Previsoes_Modelos_Redeneural, 2, 
                                     function(x) accuracy(x, dados_acidentes$Valor[109:276]))
rownames(Metricas_modelos_redeneural) <- c("ME", "RMSE", "MAE", "MPE", "MAPE")
Metricas_modelos_redeneural

#Wavelets
Previsoes_Modelos_MODWT <- matrix(NA, nrow = 168, ncol = 1)
for(i in 0:167) {
  decomposicao <- modwt(dados_acidentes$Valor[(i+ 1):(108+i)], n.levels = 3, wf = "haar") 
  dataframe_decomposicao <- as_tsibble(data.frame("Data" = dados_acidentes$Data[(i+ 1):(108+i)],
                                                  "d1" = decomposicao$d1,
                                                  "d2" = decomposicao$d2,
                                                  "d3" = decomposicao$d3,
                                                  "s3" = decomposicao$s3)) 
  Previsoes_Modelos_MODWT[i+1,] <- (dataframe_decomposicao %>% model(ARIMA(d1 ~ pdq(2,0,1) + PDQ(1,0,1) + 1)) %>% forecast(h = 1))$.mean +
    (dataframe_decomposicao %>% model(ARIMA(d2 ~ pdq(7,0,0) + PDQ(1,0,1) + 1)) %>% forecast(h = 1))$.mean +
    (dataframe_decomposicao %>% model(ARIMA(d3 ~ pdq(0,0,7) + PDQ(1,0,1) + 1)) %>% forecast(h = 1))$.mean +
    (dataframe_decomposicao %>% model(ARIMA(s3 ~ pdq(3,0,7) + PDQ(1,0,1) + 1)) %>% forecast(h = 1))$.mean  
}
colnames(Previsoes_Modelos_MODWT) <- c("MODWT")
Metricas_modelos_MODWT <- apply(Previsoes_Modelos_MODWT, 2, 
                                function(x) accuracy(x, dados_acidentes$Valor[109:276]))
rownames(Metricas_modelos_MODWT) <- c("ME", "RMSE", "MAE", "MPE", "MAPE")
Metricas_modelos_MODWT

### Modelo Final com Previsões Holt Winters
modelo_holt_winters <- dados_acidentes %>%
  model(ETS(Valor ~ error("A") + trend("A") + season("A")))

previsoes_holt_winters <- modelo_holt_winters %>% forecast(h = 4)
dados_novos <- c(296/31, 273/28, 368/31, 292/30)

dados_novos_ts <- tibble(
  Data = previsoes_holt_winters$Data,
  Real = dados_novos
) %>% as_tsibble(index = Data)

ggplot() +
  autolayer(previsoes_holt_winters, aes(colour = "Previsão"), 
            size = 1.5, level = 95, show.legend = FALSE) +
  geom_line(data = dados_novos_ts, aes(x = Data, y = Real, colour = "Valor Real"),
            size = 1.5, linetype = "dashed") +
  geom_point(data = dados_novos_ts, aes(x = Data, y = Real, colour = "Valor Real"), 
             size = 3.5) +
  scale_colour_manual(name   = "", 
                      values = c("Previsão" = "steelblue", 
                                 "Valor Real"      = "darkgreen")) +
  labs(title = "Previsão com Holt–Winters vs Valores Reais",
       x = "Data", y = "Média Diária de Homicídios") +
  theme_minimal()

#Para as seguintes previsões utilizando Séries Temporais Fuzzy, o pacote utilizado não funciona em versões atuais do R. 
#Assim, para o desenvolvimento da atividade foi usada versão 4.1.2 (2021-11-01) do R

library(AnalyzeTS)
library(lubridate)

dados <- read.csv("DadosCrimesUnidos.csv", fileEncoding = "UTF-8", stringsAsFactors = FALSE)

dados <- dados[,-1]
dados$Data <- my(dados$Data)
dados$value <- as.numeric(dados$value)
dados_acidentes <- subset(dados, Variavel == "HOMICÍDIO CULPOSO POR ACIDENTE DE TRÂNSITO")[, c(1, 3)]

dados_acidentes$value <- dados_acidentes$value/c(
  rep(c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31,
        31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31,
        31, 29, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31,
        31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31), 5), 
  c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31,
    31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31,
    31, 29, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31))

colnames(dados_acidentes) <- c("Data", "Valor")
dados_acidentes <- dados_acidentes[order(dados_acidentes$Data), ]
ano_inicial <- year(dados_acidentes$Data[1])
mes_inicial <- month(dados_acidentes$Data[1])
serie_fts <- ts(dados_acidentes$Valor,
                start = c(ano_inicial, mes_inicial),
                frequency = 12) 

#Ajuste da série com 35 partições
modelo_fuzzy <- fuzzy.ts1(serie_fts,
                          n  = 35,
                          type   = "Chen",
                          plot   = TRUE)

modelo_fuzzy <- na.omit(modelo_fuzzy)

residuos_serie_fuzzy <- (as.vector(modelo_fuzzy) - (dados_acidentes$Valor[2:276]))
acf(residuos_serie_fuzzy)

#Previsão 12 passos a frente
n_obs <- length(serie_fts)
serie_prev <- ts(c(serie_fts, rep(NA, 12)),
                 start = start(serie_fts),
                 frequency = frequency(serie_fts))
for (i in 1:12){
  print(i)
  treino <- window(serie_prev, end = time(serie_prev)[n_obs + i - 1])
  serie_fuzzy <- fuzzy.ts1(treino, 
                           n = 35,
                           type   = "Chen",
                           plot   = FALSE)
  ult_val <- as.numeric(tail(modelo_fuzzy, 1))
  serie_prev[n_obs+i] <- ult_val
}
previsoes_fuzzy <- serie_prev[276:288]

## Rolling Window
n_obs_rw <- 108
serie_prev_rw <- ts(c(serie_fts[1:108], rep(NA, 168)),
                    start = start(serie_fts),
                    frequency = frequency(serie_fts))
for (i in 0:167){
  print(i)
  treino <- ts(serie_fts[i:(108+i)])
  modelo_fuzzy <- fuzzy.ts1(treino, 
                            n = 35,
                            type   = "Chen",
                            plot   = FALSE)
  ult_val <- as.numeric(tail(modelo_fuzzy, 1))
  serie_prev_rw[(108+1+i)] <- ult_val
}

#Métricas
erros <- (serie_fts[109:276] - serie_prev_rw[109:276])
ME <- mean(erros)
eqm <- mean(erros^2)
RMSE <- sqrt(eqm)
MAE <- mean(abs(erros))
MPE <- mean((erros / serie_fts[109:276])) * 100
MAPE <- mean(abs(erros / serie_fts[109:276])) * 100

metricas_fuzzy <- data.frame("Modelo" = "Fuzzy", "ME" = ME, "RMSE" = RMSE, "MAE" = MAE, "MPE" = MPE, "MAPE" = MAPE)
metricas_fuzzy