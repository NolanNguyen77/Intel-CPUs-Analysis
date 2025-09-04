# QQ plot
par(mfrow = c(1, 1))
Desktop_data<-subset(clean_data, Vertical_Segment=="Desktop" )
qqnorm(Desktop_data$Processor_Base_Frequency)
qqline(Desktop_data$Processor_Base_Frequency)

# Shapiro-Wilk test
library(nortest)
shapiro.test(Desktop_data$Processor_Base_Frequency)

Mobile_data<-subset(clean_data, Vertical_Segment=="Mobile" )
qqnorm(Mobile_data$Processor_Base_Frequency)
qqline(Mobile_data$Processor_Base_Frequency)

library(nortest)
shapiro.test(Mobile_data$Processor_Base_Frequency)

Embedded_data<-subset(clean_data,clean_data$Vertical_Segment=="Embedded" )
qqnorm(Embedded_data$Processor_Base_Frequency)
qqline(Embedded_data$Processor_Base_Frequency)
library(nortest)
shapiro.test(Embedded_data$Processor_Base_Frequency)

Server_data<-subset(clean_data, clean_data$Vertical_Segment=="Server")
qqnorm(Server_data$Processor_Base_Frequency, main = "Q-Q Plot: Processor Base
Frequency")
qqline(Server_data$Processor_Base_Frequency, col = "black")
library(nortest)
shapiro.test(Server_data$Processor_Base_Frequency)
library(car)
leveneTest(clean_data$Processor_Base_Frequency~clean_data$Vertical_Segment)

# Thực hiện phân tích ANOVA 1 yếu tố
av <- aov(Processor_Base_Frequency ~ Vertical_Segment, data = clean_data)
summary(av)
TukeyHSD(av)