# life tables
ttz_M_2017 <- read.csv(url('https://www.ssa.gov/oact/HistEst/PerLifeTables/2017/PerLifeTables_M_Hist_TR2017.csv'),
                       header = TRUE, skip = 4)
ttz_F_2017 <- read.csv(url('https://www.ssa.gov/oact/HistEst/PerLifeTables/2017/PerLifeTables_F_Hist_TR2017.csv'),
                       header = TRUE, skip = 4)

library(dplyr)
library(ggplot2)

# 2014
M_2014 <- ttz_M_2017 %>% filter(ttz_M_2017$Year == 2014)
F_2014 <- ttz_F_2017 %>% filter(ttz_F_2017$Year == 2014)


# 0-year old
M_Px <- sapply(M_2014$l.x., function(i) i/M_2014$l.x.[1])
M_Qx <- 1 - M_Px

F_Px <- sapply(F_2014$l.x., function(i) i/F_2014$l.x.[1])
F_Qx <- 1 - F_Px


# probabilities
t <- 0:119
M_mu <- nls(M_Qx ~ 1-exp(-mu*t), data = data.frame(t, M_Qx), start = list(mu = 0.0001)) #0.009373 mu_12=mu_34, from P_34
F_mu <- nls(F_Qx ~ 1-exp(-mu*t), data = data.frame(t, F_Qx), start = list(mu = 0.0001)) #0.008205 mu_13=mu_24, from P_24

s <- seq(0, 120, 0.5)
mu_12 <- unname(coef(M_mu))
mu_34 <- mu_12
mu_13 <- unname(coef(F_mu))
mu_24 <- mu_13
mu_14 <- 0

# P_11
P_11 <- function(t){
  exp(-t*(mu_12 + mu_13 + mu_14))
}

# P_12
P_12 <- function(t){
  (mu_12/(mu_12 + mu_13 + mu_14 - mu_24))*(exp(-t*mu_24) - exp(-t*(mu_12 + mu_13 + mu_14)))
}

# P_13
P_13 <- function(t){
  (mu_13/(mu_12 + mu_13 + mu_14 - mu_34))*(exp(-t*mu_34) - exp(-t*(mu_12 + mu_13)))
}

# P_22
P_22 <- function(s){
  exp(-mu_24*s)
}

# P_33
P_33 <- function(s){
  exp(-mu_34*s)
}

# P_14
P_14 <- function(t){
  mu_12*mu_24*(exp(-t*(mu_12 + mu_13))/(mu_12 + mu_13) - exp(-t*mu_24)/mu_24 )/(mu_12 + mu_13 - mu_24)
  +mu_13*mu_34*(exp(-t*(mu_12 + mu_13))/(mu_12 + mu_13) - exp(-t*mu_34)/mu_34 )/(mu_12 + mu_13 - mu_34) + 1
}

# P_24
P_24 <- function(s){
  1 - P_22(s)
}

# P_34
P_34 <- function(s){
  1 - P_33(s)
}

# plots
p11 <- P_11(s); p12 <- P_12(s); p13 <- P_13(s); p14 <- P_14(s)
p22 <- P_22(s); p24 <- P_24(s)
p33 <- P_33(s); p34 <- P_34(s)

install.packages('latex2exp')

library(ggplot2)
library(tidyr)
library(latex2exp)

df1 <- data.frame(s,p11,p12,p13,p14)
df_long1 <- gather(df1, key = "variable", value = "value", -s)
legend_names <- c(TeX("$P_{11}$"), TeX("$P_{12}$"), TeX("$P_{13}$"), TeX("$P_{14}$"))


ggplot(df_long1, aes(x = s, y = value, color = variable)) +
  geom_line() +
  labs(x = "Time", y = "Probability", title = "Transition probabilities for state 1") +
  theme_minimal() + ylim(c(0,1)) +
  scale_color_manual(values = c("red", "blue", "darkgreen", "orange"), labels = legend_names) +
  theme(plot.title = element_text(hjust = 0.5), legend.title = element_blank(), legend.text = element_text(size=11))


df4 <- data.frame(s,p22,p24,p33,p34)
df_long4 <- gather(df4, key = "variable", value = "value", -s)
legend_names <- c(TeX("$P_{22}$"), TeX("$P_{24}$"), TeX("$P_{33}$"), TeX("$P_{34}$"))


ggplot(df_long4, aes(x = s, y = value, color = variable)) +
  geom_line() +
  labs(x = "Time", y = "Probability", title = "Transition probabilities for state 2 and 3") +
  theme_minimal() + ylim(c(0,1)) +
  scale_color_manual(values = c("red", "blue", "darkgreen", "orange"), labels = legend_names) +
  theme(plot.title = element_text(hjust = 0.5), legend.title = element_blank(), legend.text = element_text(size=11))


df2 <- data.frame(s,p22,p24)
df_long2 <- gather(df2, key = "variable", value = "value", -s)
legend_names <- c(TeX("$P_{22}$"), TeX("$P_{24}$"))

ggplot(df_long2, aes(x = s, y = value, color = variable)) +
  geom_line() +
  labs(x = "Time", y = "Probability", title = "Transition probabilities for state 2") +
  theme_minimal() + ylim(c(0,1)) +
  scale_color_manual(values = c("red", "blue"), labels = legend_names) +
  theme(plot.title = element_text(hjust = 0.5), legend.title = element_blank(), legend.text = element_text(size=11))


df3 <- data.frame(s,p33,p34)
df_long3 <- gather(df3, key = "variable", value = "value", -s)
legend_names <- c(TeX("$P_{33}$"), TeX("$P_{34}$"))

ggplot(df_long3, aes(x = s, y = value, color = variable)) +
  geom_line() + ylim(c(0,1)) +
  labs(x = "Time", y = "Probability", title = "Transition probabilities for state 3") +
  theme_minimal() +
  scale_color_manual(values = c("red", "blue"), labels = legend_names) +
  theme(plot.title = element_text(hjust = 0.5), legend.title = element_blank(), legend.text = element_text(size=11))


s <- 0:119
dfM <- data.frame(s,P_34(s), M_Qx)
df_longM <- gather(dfM, key = "variable", value = "value", -s)
legend_names <- c('Life tables', 'Fitted')


ggplot(df_longM, aes(x = s, y = value, color = variable)) +
  geom_line() +
  labs(x = "Time", y = "Probability", title = "Comparison of death death probabilities for men") +
  theme_minimal() + ylim(c(0,1)) +
  scale_color_manual(values = c("red", "blue"), labels = legend_names) +
  theme(plot.title = element_text(hjust = 0.5), legend.title = element_blank(), legend.text = element_text(size=11))


dfW <- data.frame(s,P_24(s), F_Qx)
df_longW <- gather(dfW, key = "variable", value = "value", -s)


ggplot(df_longW, aes(x = s, y = value, color = variable)) +
  geom_line() +
  labs(x = "Time", y = "Probability", title = "Comparison of death death probabilities for women") +
  theme_minimal() + ylim(c(0,1)) +
  scale_color_manual(values = c("red", "blue"), labels = legend_names) +
  theme(plot.title = element_text(hjust = 0.5), legend.title = element_blank(), legend.text = element_text(size=11))




#APV(p)
i <- 0.02 
p_t <- 10 

v <- function(t) {
  return ((1 + i) ^ (-t))
}

APV_premium <- function() {  
  age_max <- 100
  starting_age <- 30
  t_max <- age_max - starting_age
  
  apv <- sum(sapply(1:t_max, function(t) p_t * v(t - 1) * P_11(t - 1)))
  return (apv)
}

APV_premium_value <- APV_premium()



#APV(c)
max_age <- 100
c <- 10000
N <- 1000

v <- 1 / (1 + i)

calculate_term <- function(k) {
  term1 <- exp(-mu_12) - 1
  term2 <- exp(-mu_13) - 1
  
  return(v^k * term1 * term2)
}

PV <- (exp(-mu_12) - 1)*(exp(-mu_13) - 1)*c*sum(v^{1:100})