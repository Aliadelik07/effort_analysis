library(readr)
df <- read_csv("/Users/ali/Downloads/Check_list - Sheet1.csv")

df$theta <- as.numeric(df$theta)
df$alpha <- as.numeric(df$alpha)
df$beta <- as.numeric(df$beta)


# theta
m1 <- lm(theta ~ sub, data = df)
m2 <- lm(theta ~ strategy, data = df)
m3 <- lm(theta ~ sub + strategy, data = df)
AIC(m1, m2, m3)

#alpha
m1 <- lm(alpha ~ sub, data = df)
m2 <- lm(alpha ~ strategy, data = df)
m3 <- lm(alpha ~ sub + strategy, data = df)
AIC(m1, m2, m3)

#beta
m1 <- lm(beta ~ sub, data = df)
m2 <- lm(beta ~ strategy, data = df)
m3 <- lm(beta ~ sub + strategy, data = df)
AIC(m1, m2, m3)

# the results says sub is a better predictor than strategy

#histogram by strategy
library(ggplot2)

ggplot(df, aes(x = theta, color = strategy)) +
  geom_density(size = 1.2) +
  theme_bw()

ggplot(df, aes(x = alpha, color = strategy)) +
  geom_density(size = 1.2) +
  theme_bw()

ggplot(df, aes(x = beta, color = strategy)) +
  geom_density(size = 1.2) +
  theme_bw()


