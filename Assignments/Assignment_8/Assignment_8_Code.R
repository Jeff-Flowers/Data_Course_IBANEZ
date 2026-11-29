library(modelr)
library(easystats)
library(broom)
library(tidyverse)
library(fitdistrplus)
library(ggplot2)

mush <- read.csv("mushroom_growth.csv", header = T)
glimpse(mush)

### Plots for each explanatory variable.
# Species
boxplot(mush$GrowthRate ~ mush$Species)
# P. cornucopiae does seem to have a higher upper half on their growth rate.

# Nitrogen
ggplot(mush, aes(x = Nitrogen, y = GrowthRate)) +
  geom_point()
# Little visible correlation. Maybe a bump at 20.

# Light
ggplot(mush, aes(x = Light, y = GrowthRate, color = Species))+
  geom_point()
boxplot(mush$GrowthRate ~ mush$Light)
# Weak positive correlation?

# Humidity
boxplot(mush$GrowthRate ~ mush$Humidity)
# Preference for high humidity?

# Temperature
boxplot(mush$GrowthRate ~ mush$Temperature)
# Preference for 20 degrees?

### Models
# Growth rate as a function of Nitrogen
mod1 <- lm(GrowthRate ~ Nitrogen, data = mush)
# Growth rate as a function of Nitrogen (Nonlinear)
mod2 <- lm(GrowthRate ~ Nitrogen + I(Nitrogen^2), data = mush)
# Takes all possible explanatory variables into account without interaction
mod3 <- lm(GrowthRate ~ Species + Light + Nitrogen + Humidity + Temperature, data = mush)
# Takes all possible explanatory variables into account with interaction
mod4 <- lm(GrowthRate ~ Species * Light * Nitrogen * Humidity * Temperature, data = mush)
# Takes all possible explanatory variable into account with interaction and allows the Nitrogen contribution to be nonlinear)
mod5 <- lm(GrowthRate ~ Species * Light * Humidity * Temperature * (Nitrogen + I(Nitrogen^2)) , data = mush)

mse1 <- mean(mod1$residuals^2)
mse2 <- mean(mod2$residuals^2)
mse3 <- mean(mod3$residuals^2)
mse4 <- mean(mod4$residuals^2)
mse5 <- mean(mod5$residuals^2)
c(mod1 = mse1, mod2 = mse2, mod3 = mse3, mod4 = mse4, mod5 = mse5)
###    mod1     mod2     mod3     mod4     mod5 
### 9723.331 8933.455 5146.039 2332.378 1231.669 
### It would seem that mod5 is most accurate with the lowest MSE. 
rs1 <- summary(mod1)$adj.r.squared
rs2 <- summary(mod2)$adj.r.squared
rs3 <- summary(mod3)$adj.r.squared
rs4 <- summary(mod4)$adj.r.squared
rs5 <- summary(mod5)$adj.r.squared
c(mod1 = rs1, mod2 = rs2, mod3 = rs3, mod4 = rs4, mod5 = rs5)
### mod5 also has the highest adjusted r squared. However, looking at the full summary of mod5, only a few of the relationships are statistically significant.
### Specifically light and nitrogen seems to be a thing. Also temperature somewhat. Those are the values with a sub .01 p value. Ill make a model for them.
summary(mod5)
mod6 <- lm(GrowthRate ~ Light * Temperature * (Nitrogen + I(Nitrogen^2)), data = mush)
mod7 <- lm(GrowthRate ~ Temperature + (Light * (Nitrogen + I(Nitrogen^2))), data = mush)
mod8 <- lm(GrowthRate ~ Light * (Nitrogen + I(Nitrogen^2)), data = mush)
mod_bic <- step(mod5, k = log(nrow(mush)), trace = 0)
summary(mod_bic)
summary(mod6)
summary(mod7)
summary(mod8)
### Oh my god bruh these models get worse the more I try to prune them. Its almost like I need to use all the factors somehow, with fewer junctions.
mod9 <- lm(GrowthRate ~ (Species + Humidity + Temperature) * Light * (Nitrogen + I(Nitrogen^2)), data = mush)
summary(mod9)
### Nope. Looks like modbic, with its stupid auto-generated forula, is the best model. High rsquared, low mse, less complicated than mod5.

inrange <- expand.grid(
  Species     = c("P.cornucopiae", "P.ostreotus"),
  Light       = c(0, 10, 20),
  Nitrogen    = seq(0, 45, by = 5),
  Humidity    = c("Low", "High"),
  Temperature = c(20, 25)
)
outrange <- expand.grid(
  Species     = c("P.cornucopiae", "P.ostreotus"),
  Light       = c(0, 10, 20, 30, 40, 50),
  Nitrogen    = seq(0, 100, by = 5),
  Humidity    = c("Low", "High"),
  Temperature = c(15, 20, 25, 30, 35)
)
inrange <- inrange |>
  add_predictions(mod_bic)
outrange <- outrange |>
  add_predictions(mod_bic)

inrange |> arrange(desc(pred)) |> head(10)
outrange |> arrange(desc(pred)) |> head(10)
mush |> arrange(desc(GrowthRate)) |> head(10)

inrange |> arrange(pred) |> head(10)
outrange |> arrange(pred) |> head(10)

### Ok im done messing around. Time to plot. The plot this produces uses a lot of hypothetical data and places it with the real data, but it looks messy due to the number of factors
newmush <- mush
newmush <- newmush |>
  add_predictions(mod_bic)
newmush$DataType <- "Real"
inrange$DataType <- "Hypothetical"
fullmush <- full_join(newmush, inrange)
ggplot(data = fullmush, aes(x = Nitrogen, y = coalesce(GrowthRate, pred), color = DataType)) +
  geom_point()
### This one just compares the predicted and real values
longmush <- newmush |>
  pivot_longer(
    cols = c(GrowthRate, pred),
    names_to = 'ValueType',
    values_to = "Rate"
  )
ggplot(data = longmush, aes(x = Nitrogen, y = Rate, color = ValueType)) +
  geom_point()
### Feel free to swap nitrogen with another explanatory variable

nonlin <- read.csv("non_linear_relationship.csv")
glimpse(nonlin)
ggplot(nonlin, aes(predictor, response)) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x + I(x^2), se = F)
nonmod <- lm(response ~ predictor + I(predictor^2), data = nonlin)

