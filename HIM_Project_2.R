library("readxl")
library("latex2exp")
library("ggplot2")
library("tidyr")

ttz_M_2017 <- read.csv(url('https://www.ssa.gov/oact/HistEst/PerLifeTables/2017/PerLifeTables_M_Hist_TR2017.csv'),
                       header = TRUE, skip = 4)
ttz_F_2017 <- read.csv(url('https://www.ssa.gov/oact/HistEst/PerLifeTables/2017/PerLifeTables_F_Hist_TR2017.csv'),
                       header = TRUE, skip = 4)



# ZADANIE 1

tPx <- function(x, t, ttz){
  
  z <- ttz[x+1+t]/ttz[x+1] # x-age, t-years to survive
  
  return(z)
  
}

tQx <- function(x, t, ttz){
  
  z <- 1 - ttz[x+1+t]/ttz[x+1] # x-age, t-years to death
  
  return(z)
  
}

v <- 1/1.02
c12 <- 10^4
c13 <- 10^4 
c14 <- 25000
b2 <- 10^3
b3 <- 10^3

tPx_fun <- function(x,t,data){
  
  life_prob <- c()  #vector of probabilities to survive t years (from 0 to t) by person at age x
  l_x <- data[x+1]
  
  for(i in 1:(t+1)){
    
    life_prob <- c(life_prob, data[x+i]/l_x)
    
  }
  
  return(life_prob)
  
}



# ZADANIE 2

zad2 <- function(x){
  tP_M <- tPx_fun(x, 50, ttz_M_2017$l.x.)
  tP_K <- tPx_fun(x, 50, ttz_F_2017$l.x.)
  
  tQ_M <- 1 - tPx_fun(x, 50, ttz_M_2017$l.x.)
  tQ_K <- 1 - tPx_fun(x, 50, ttz_F_2017$l.x.)
  
  v <- 1/1.02
  
  
  # porbabilities of surviving k years and dying within one year: k|q_x = k+1q_x - kq_x
  
  
  k_Q_M <- diff(tQ_M)
  k_Q_K <- diff(tQ_K)
  
  c12 <- 10000; c13 <- 10000; c14 <- 25000; b2 <- 1000; b3 <- 1000
  
  pi1 <- sum( v^(1:50) * ( c12*k_Q_M*tP_K[-1] + c13*k_Q_K*tP_M[-1] + c14*k_Q_K*k_Q_M ) ) +
    sum( v^(1:50) * ( b2*tQ_M[-1]*tP_K[-1] + b3*tQ_K[-1]*tP_M[-1] ) )
  
  return(pi1)
}



df <- data.frame(x = 30:50, p = sapply(30:50, zad2))

ggplot(df, aes(x = x, y = p)) + 
  geom_line(linewidth = 1) + 
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 12),
        axis.text.y = element_text(size = 12)) +
  ggtitle(TeX("Single premium $\\pi_1(0)$ for age x")) +
  ylab('')



# ZADANIE 3 

zad3 <- function(x){
  tpm2 <- tPx_fun(x, 50, ttz_M_2017$l.x.)
  tpk2 <- tPx_fun(x, 50, ttz_F_2017$l.x.)
  pi1 <- zad2(x)
  
  p <- pi1 / sum( v^(0:49) * tpm2[-51]*tpk2[-51] )
  return(p)
}

df <- data.frame(x = 30:50, p = sapply(30:50, zad3))

ggplot(df, aes(x = x, y = p)) + 
  geom_line(size = 1) + 
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 12),
        axis.text.y = element_text(size = 12)) +
  ggtitle(TeX("Annual premium $p$ for age x")) +
  ylab('')



# ZADANIE 4

tPx <- function(x, t, ttz){
  
  z <- ttz[x+1+t]/ttz[x+1] # x-age, t-years to survive
  
  return(z)
  
}

tQx <- function(x, t, ttz){
  
  z <- 1 - ttz[x+1+t]/ttz[x+1] # x-age, t-years to survive
  
  return(z)
  
}

# reserves

p <- zad3(30)

# three elements of V1 reserve

# APV of lump sum payments
v11 <- function(i){
  
  tPx_M <- tPx(30+i, 1:(50-i), ttz_M_2017$l.x.)
  tPx_F <- tPx(30+i, 1:(50-i), ttz_F_2017$l.x.)
  
  tQx_M <- tQx(30+i, 0:(50-i), ttz_M_2017$l.x.)
  tQx_F <- tQx(30+i, 0:(50-i), ttz_F_2017$l.x.)
  
  sum( v^(1:(50-i)) * ( (c12*(tQx_M[-1]-tQx_M[-length(tQx_M)])*(tPx_F)) + (c13*(tQx_F[-1]-tQx_F[-length(tQx_F)])*(tPx_M)) +
                          (c14*(tQx_M[-1]-tQx_M[-length(tQx_M)])*(tQx_F[-1]-tQx_F[-length(tQx_F)])) ))
  
}

# APV of annuities payments
v12 <- function(i){
  
  tPx_M <- tPx(30+i, 1:(50-i), ttz_M_2017$l.x.)
  tPx_F <- tPx(30+i, 1:(50-i), ttz_F_2017$l.x.)
  
  tQx_M <- tQx(30+i, 1:(50-i), ttz_M_2017$l.x.)
  tQx_F <- tQx(30+i, 1:(50-i), ttz_F_2017$l.x.)
  
  sum( v^(1:(50-i)) * (b2*(tQx_M*tPx_F) + b3*(tQx_F*tPx_M)) )
  
}

# annual premium
v13 <- function(i){
  
  tPx_M <- tPx(30+i, 0:(49-i), ttz_M_2017$l.x.)
  tPx_F <- tPx(30+i, 0:(49-i), ttz_F_2017$l.x.)
  
  p*sum(v^(0:(49-i))*tPx_M*tPx_F)
  
}

V1 <- sapply(0:49, function(i){
  
  v11(i) + v12(i) - v13(i)
  
})

V2 <- sapply(1:50, function(i){
  
  sum(v^(0:(50-i))*(b2*tPx(30+i, 50-i, ttz_F_2017$l.x.)))
  
})

V3 <- sapply(1:50, function(i){
  
  sum(v^(0:(50-i))*(b3*tPx(30+i, 50-i, ttz_M_2017$l.x.)))
  
})

df <- data.frame(t = 0:50, V1 = c(V1, NA))
df$V2 <- c(NA, V2)
df$V3 <- c(NA, V3)

ggplot(df, aes(x = t, y = V1)) +
  geom_line(size = 1) +
  theme_minimal()

ggplot(df, aes(x = t)) +
  geom_line(aes(y = V1, color = "V1"), size = 1) +
  geom_line(aes(y = V2, color = "V2"), size = 1) +
  geom_line(aes(y = V3, color = "V3"), size = 1) +
  scale_color_manual(values = c("V1" = "blue", "V2" = "red", "V3" = "green"), name = '') +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 12),
        axis.text.y = element_text(size = 12)) +
  labs(title='Reserves at time t') +
  ylab('')




# ZADANIE 5

P <- c(1, 0, 0, 0) # transition probabilities (we start at t=0)

insurance_path <- function(P, n, v, c12,c13,c14, b2,b3, p, u=0, r=0){
  
  states <- c(1, 2, 3, 4)
  
  state <- 1  # starting state
  cash <- u   # budget in a given year (equal to u at t=0)
  time <- 0    
  
  TIME <- c()
  MONEY <- c()  # vector representing budget in the following years
  S <- c()      # vector of visited states
  
  while (state==1 && time<n) {
    
    cash <- p + p*r
    time <- time + 1
    
    state <- sample(states, size = 1, prob = P)
    
    tPx_M <- tPx(30+time, 1, ttz_M_2017$l.x.)
    tPx_F <- tPx(30+time, 1, ttz_F_2017$l.x.)
    tQx_M <- tQx(30+time, 1, ttz_M_2017$l.x.)
    tQx_F <- tQx(30+time, 1, ttz_F_2017$l.x.)
    
    P <- c(tPx_F*tPx_M, tPx_F*tQx_M, tQx_F*tPx_M, tQx_F*tQx_M)
    
    TIME <- c(TIME, time)
    MONEY <- c(MONEY, cash)
    S <- c(S, state)
    
  }
  
  if (state==2 && time<n){ # woman is alive
    
    states <- c(2, 4)
    
    while (state==2 && time<n) {
      
      cash <- - b2 - c12
      time <- time + 1
      
      tPx_F <- tPx(30+time, 1, ttz_F_2017$l.x.)
      tQx_F <- tQx(30+time, 1, ttz_F_2017$l.x.)
      
      P <- c(tPx_F, tQx_F)
      
      state <- sample(states, size = 1, prob = P)
      
      TIME <- c(TIME, time)
      MONEY <- c(MONEY, cash)
      S <- c(S, state)
      
      c12 <- 0
    }
    
  }
  
  if (state==3 && time<n){ # man is alive
    
    states <- c(3, 4)
    
    while (state==3 && time<n) { 
      
      cash <- - b3 - c13
      time <- time + 1
      
      tPx_M <- tPx(30+time, 1, ttz_M_2017$l.x.)
      tQx_M <- tQx(30+time, 1, ttz_M_2017$l.x.)
      
      P <- c(tPx_M, tQx_M)
      
      state <- sample(states, size = 1, prob = P)
      
      TIME <- c(TIME, time)
      MONEY <- c(MONEY, cash)
      S <- c(S, state)
      
      c13 <- 0
    }
    
  }
  
  if (state==4 && time<n){
    
    if (S[length(S)] == 1){
      
      cash <- - c14
      MONEY <- c(MONEY, cash)
      
      k <- 50-length(MONEY)
      
    }
    else{
      
      cash <- cash
      MONEY <- c(MONEY, cash)
      
      k <- 50-length(MONEY)
      
    }
    
    MONEY <- c(MONEY, rep(0, 50 - length(MONEY)))
    TIME <- c(TIME, (time+1):50)
    S <- c(S, rep(4, 50 - length(S)))
    
  }
  
  # print(length(MONEY))
  # print(length(TIME))
  # print(length(S))
  
  df <- data.frame(time = TIME, money = MONEY, state = S)
  
  return(df)
  
}



# ZADANIE 6


M <- matrix(0, 50, 100)

for (i in 1:100) {
  
  paths <- sapply(1:1000, function(i){
    
    insurance_path(P, 50, v, c12,c13,c14, b2,b3, p)$money
    
  })
  
  single_path <- apply(paths, 1, sum)
  
  # k <- which(single_path > 0)
  # single_path[k] <- single_path[k]*1.02
  
  for(i in 2:50){
    
    if(single_path[i-1] > 0){
      
      single_path[i] <- single_path[i-1]*1.02 + (single_path[i] - single_path[i-1])
      
    }
    
  }
  
  M[,i] <- single_path
  
}

mean(apply(M, 2, min)<=0)



# ZADANIE 7
n <- 100
M <- matrix(0, 50, n)

p_ruin <- 1
u_0 <- 6.8*10^6 

while (p_ruin > 0.005) {
  
  for (i in 1:n) {
    
    paths <- sapply(1:1000, function(i){
      
      insurance_path(P, 50, v, c12,c13,c14, b2,b3, p, u=u_0)$money
      
    })
    
    m <- apply(paths, 2, cumsum)      # capital for each pair
    single_path <- apply(m, 1, sum)   # capital for single path
    M[,i] <- single_path + u_0
    
  }
  
  print(u_0)
  print(p_ruin)
  
  p_ruin <- mean(apply(M, 2, min)<=0)
  u_0 <- u_0 + 10^5
  
}

paths_df <- as.data.frame(M)
paths_df$row <- 1:nrow(paths_df)
df_long <- paths_df %>%
  pivot_longer(cols = -row, names_to = "column", values_to = "value")

ggplot(df_long, aes(x = row, y = value, group = column)) +
  geom_line(alpha = 0.3) +
  labs(title = "50 years - Capital",
       x = "Year",
       y = "Value") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 12),
        axis.text.y = element_text(size = 12)) +
  geom_hline(yintercept = 0, color = 'red')



# ZADANIE 8
M <- matrix(0, 50, n)

p_ruin <- 0.5
r_0 <- 0.35 # markup
u_0 <- 0

while (p_ruin > 0.005) {
  
  for (i in 1:n) {
    
    paths <- sapply(1:1000, function(i){
      
      insurance_path(P, 50, v, c12,c13,c14, b2,b3, p, u=u_0, r=r_0)$money
      
    })
    
    m <- apply(paths, 2, cumsum)      # capital for each pair
    single_path <- apply(m, 1, sum)   # capital for single path 
    M[,i] <- single_path + u_0
    
  }
  
  print(r_0)
  p_ruin <- mean(apply(M, 2, min) < 0)
  
  print(p_ruin)
  r_0 <- r_0 + 0.01
  
}

paths_df <- as.data.frame(M)
paths_df$row <- 1:nrow(paths_df)
df_long <- paths_df %>%
  pivot_longer(cols = -row, names_to = "column", values_to = "value")

ggplot(df_long, aes(x = row, y = value, group = column)) +
  geom_line(alpha = 0.3) +
  labs(title = "50 years - Capital",
       x = "Year",
       y = "Value") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 12),
        axis.text.y = element_text(size = 12)) +
  geom_hline(yintercept = 0, color = 'red')

