install.packages("HistData")

library(HistData)

data("GaltonFamilies")

str(GaltonFamilies)
View(GaltonFamilies)
names(GaltonFamilies)
#Корелацията между недубликирани родители *защото един родител може да има повече от 1 дете*
parents <- GaltonFamilies[!duplicated(GaltonFamilies$family), ]
cor.test(parents$father , parents$mother)

#Модел на момчетата в случая с qq плот 
m<-lm(childHeight~father + mother ,gender == 'male', data=GaltonFamilies)
m
summary(m)
sigma(m)
qqnorm(residuals(m))
qqline(residuals(m))
sigma(m)/mean(GaltonFamilies$childHeight[GaltonFamilies$gender == 'male'])
shapiro.test(residuals(m))
plot(fitted(m), residuals(m))
abline(h = 0)

#Модел на момичетата с qq плот 
f<-lm(childHeight~father + mother ,gender == 'female', data=GaltonFamilies)
f
summary(f)
sigma(f)
qqnorm(residuals(f))
qqline(residuals(f))
sigma(f)/mean(GaltonFamilies$childHeight[GaltonFamilies$gender == 'female'])
shapiro.test(residuals(f))
plot(fitted(f), residuals(f))
abline(h = 0)

#Сравнения
predict(m, data.frame(father = 70, mother = 64))
predict(f, data.frame(father = 70, mother = 64))

