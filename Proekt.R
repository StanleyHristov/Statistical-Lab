rm(list=ls())

library(HistData)

data("GaltonFamilies")
str(GaltonFamilies)
View(GaltonFamilies)
names(GaltonFamilies)

parents <- GaltonFamilies[!duplicated(GaltonFamilies$family), ]

x <- parents$father
y <- parents$mother

plot(x,y)

model <- lm(y~x)
abline(model,col='purple',lwd=3)

shapiro.test(x)
shapiro.test(y)

cor(x,y)
cor.test(x,y)


boys <- subset(GaltonFamilies, gender == 'male')
girls <- subset(GaltonFamilies, gender == 'female')

model_boys <- lm(childHeight~father+mother,data=boys)
model_girls <- lm(childHeight~father+mother,data=girls)

summary(model_boys)
summary(model_girls)