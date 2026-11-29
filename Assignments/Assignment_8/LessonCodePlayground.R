library(modelr)
library(easystats)
library(broom)
library(tidyverse)
library(fitdistrplus)
library(ggplot2)
install.packages("easystats")
install.packages("fitdistrplus")

data("mtcars")
glimpse(mtcars)

mod1 <- lm(mpg ~ disp, data = mtcars)
summary(mod1)

mush <- read.csv("mushroom_growth.csv", header = T)
glimpse(mush)

ggplot(data = mtcars, mapping = aes(disp, mpg)) +
  geom_point() +
  geom_smooth(method = lm)

df <- mtcars |>
  add_predictions(mod1) |>
  mutate(resid = mpg - pred)
glimpse(df)
df |> dplyr::select("mpg","pred", "resid")

newdf <- data.frame(disp = seq(from = 500, to = 1000, by = 10))
pred <- predict(mod1, newdata = newdf)
predd <- data.frame(disp = newdf$disp, pred = pred)
df$PredictionType <- "Real"
predd$PredictionType <- "Hypothetical"

fullpred <- full_join(df,predd)
ggplot(data = fullpred, aes(x = disp, y = pred, color = PredictionType)) +
  geom_point() +
  geom_point(aes(y=mpg),color = "black")
report(mod1)
