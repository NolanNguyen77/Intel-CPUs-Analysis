#tai cac thu vien can thiet
library(readxl)
library(stringr)
library(tidyr)
library(dplyr)
library(zoo)
library(Metrics)
library(caret)
library(MASS)
library(ggplot2)
library(reshape2)
library(mltools)
library(DescTools)
library(plotly)
library(readr)
library(GGally)
library(corrplot)
library(nortest)
library(broom)
Intel_CPUs <- read_csv("C:/Users/ADMIN/Documents/242/XSTK/BTL/BTL/Intel_CPUs.csv")#Lua chon cac bien 
clean_data <- Intel_CPUs[, c(
  "Vertical_Segment",
  "Lithography",
  "Processor_Base_Frequency",
  "Cache",
  "TDP",
  "Bus_Speed",
  "Launch_Date" 
)]

summary(clean_data)
print(apply(is.na(clean_data),2,sum))#Tinh so cac gia tri khuyet cua tung bien

### Xu li so lieu khuyet ###
# Vertical Segment và Launch Date
clean_data$Vertical_Segment<-as.factor(clean_data$Vertical_Segment)
clean_data$Year<- as.numeric(gsub(".*\\'", "", clean_data$Launch_Date))
clean_data$Year<-ifelse(clean_data$Year<18,
clean_data$Year+2000,clean_data$Year+1900)
clean_data<-subset(clean_data,select=-c(Launch_Date))
# Cache, Lithography, TDP, Bus Speed, Processor_Base_Frequency
clean_data$Lithography <- as.numeric( gsub("nm","",clean_data$Lithography) )
unit <- sub( ".* ([A-Za-z]+)$", "\\1", clean_data$Processor_Base_Frequency )
# Processor_Base_Frequency, Cache, TDP, Bus_Speed
clean_data$Processor_Base_Frequency <- as.numeric(  gsub("[^0-9\\.]", "", 
    clean_data$Processor_Base_Frequency) )
clean_data$Processor_Base_Frequency <- ifelse( unit=="MHz", clean_data$Processor_Base_Frequency/1000, 
    clean_data$Processor_Base_Frequency )
unit <- sub( "\\d+\\ ?","",clean_data$Cache )
unit <- sub( " .*","",unit )  
clean_data$Cache <- as.numeric( sub( " .*","",clean_data$Cache ) )
clean_data$Cache <- ifelse( unit=="KB",clean_data$Cache/1000,clean_data$Cache )
clean_data$TDP <- as.numeric( sub( " .*","",clean_data$TDP ) ) 
unit <- sub( "\\d+\\.?\\d*\\ ","",clean_data$Bus_Speed )
unit <- sub( " .*","",unit )
clean_data$Bus_Speed <- as.numeric( sub( " .*","",clean_data$Bus_Speed ) )
clean_data$Bus_Speed <- ifelse( clean_data$Bus_Speed==0, NA,clean_data$Bus_Speed )
clean_data$Bus_Speed <- ifelse( unit=="MHz", clean_data$Bus_Speed/1000, clean_data$Bus_Speed/2 )


clean_data <- na.omit(clean_data)
dim( clean_data )

#########  Thống kê mô tả #########

# Histogram
par(mfrow = c(1, 2))
main_title <- "Histogram of Bus_Speed"
hist(clean_data$Bus_Speed, xlab = "Bus_Speed",main = "", labels = TRUE,ylim = c(0, 800),col = "skyblue")
hist(clean_data$Bus_Speed,breaks = seq(0, 5, by = 1),xlab = "Bus_Speed", main = "",labels = TRUE,ylim = c(0, 800),col = "skyblue")
mtext(main_title, side = 3, outer = TRUE, line =-2, cex = 1.5)

# Boxplot
boxplot(
Bus_Speed ~ Vertical_Segment,
data = clean_data,
main = "Boxplot of Bus_Speed by Vertical_Segment",
xlab = "Vertical_Segment",
ylab = "Bus_Speed",
col = c("LightSkyBlue", "SkyBlue", "SteelBlue")
)

# Đồ thị phân tán
desktop=subset(clean_data,clean_data$Vertical_Segment=="Desktop")
embedded=subset(clean_data,clean_data$Vertical_Segment=="Embedded")
mobile=subset(clean_data,clean_data$Vertical_Segment=="Mobile")
server=subset(clean_data,clean_data$Vertical_Segment=="Server")
par(mfrow = c(2, 2))
plot (main = "Desktop",desktop$Year,desktop$Bus_Speed,
xlab = "Year",ylab = "Bus_Speed",col = "DodgerBlue")
plot (main = "Embedded",embedded$Year,embedded$Bus_Speed,

xlab = "Year",ylab = "Bus_Speed",col = "DodgerBlue")
plot (main = "Mobile",mobile$Year, mobile$Bus_Speed,
xlab = "Year",ylab = "Bus_Speed",col = "DodgerBlue")  
plot (main = "Server",server$Year,server$Bus_Speed,
xlab = "Year",ylab = "Bus_Speed",col = "DodgerBlue")

# Đồ thị ma trận tương quan
numeric_data <- clean_data[, c("Lithography", "Processor_Base_Frequency", "Cache",
"TDP", "Bus_Speed")]
matrix_data <- cor(numeric_data)
corrplot(matrix_data, method = "number")

#########  Thống kê suy diễn #########
#Doc du lieu da duoc xu ly va lay tat ca cac gia tri cua Lithograph
data = read.csv("C:/Users/ADMIN/Documents/242/XSTK/BTL/BTL/file.csv")
lithography = data$Lithography

#Lay cac gia tri cua Lithography <= 22 nm
good_lithography = lithography[lithography <= 22]

#Tinh cac dac trung cua mau
n = length(lithography)
m = length(good_lithography)
f = m / n

#Tim gia tri z-score tai alpha/2
conf = 0.95
alpha = 1- conf
z_score = qnorm(1- alpha/2)

#Tim nguong sai so
e = z_score * (sqrt(f * ( 1- f) / n))

#Trinh bay ket qua
lower_bound = f- e
upper_bound = f + e
cat (" Khoang uoc luong can tim: (",lower_bound , "; ", upper_bound , ")", sep =
"")
#Doc du lieu da duoc xu ly va lay tat ca cac gia tri cua Lithograph
data = read.csv("C:/Users/ADMIN/Documents/242/XSTK/BTL/BTL/file.csv")
lithography = data$Lithography

#Lay cac gia tri cua Lithograph <= 22 nm
good_lithography = lithography[lithography <= 22]

#Tinh cac dac trung cua mau 
n = length(lithography)
m = length(good_lithography)
f = m / n


prop.test(
x = m,
n = n,
alternative = "two.sided",
conf.level = 0.95
)
#Trich du lieu Lithography theo 2 nhom
nhom1 = data$Lithography[data$Year < 2010]
nhom2 = data$Lithography[data$Year >= 2010]

library ( ggpubr )
ggqqplot ( nhom1,xlab = "Nhom 1", ylab = "Lithography")
ggqqplot ( nhom2,xlab = "Nhom 2", ylab = "Lithography")

# Trich du lieu Lithography theo 2 nhom
nhom1 = data $Lithography[ data $ Year < 2010]
nhom2 = data $Lithography[ data $ Year >= 2010]
shapiro.test ( nhom1 )
shapiro.test ( nhom2 )

#Trich du lieu Lithography theo 2 nhom
nhom1 = data$Lithography[data$Year < 2010]
nhom2 = data$Lithography[data$Year >= 2010]

#Tim gia tri z-score tai alpha
alpha = 0.05
z_score = qnorm(1- alpha)

#Tinh toan va in ket qua
size_nhom1 = length(nhom1)
size_nhom2 = length(nhom2)
tb_nhom1 = mean(nhom1)
tb_nhom2 = mean(nhom2)
sd_nhom1 = sd(nhom1)
sd_nhom2 = sd(nhom2)

Z_qs = (tb_nhom1- tb_nhom2) / sqrt(sd_nhom1^2/ size_nhom1 + sd_nhom2^2 / size_nhom2)

cat("Z_score =", z_score, "Z_qs =", Z_qs, "\n")

#Trich du lieu Lithography theo 2 nhom

nhom1 = data$Lithography[data$Year < 2010]
nhom2 = data$Lithography[data$Year >= 2010]
#Tim gia tri z-score tai alpha
alpha = 0.05
z_score = qnorm(1- alpha)
#Tinh toan va in ket qua
size_nhom1 = length(nhom1)
size_nhom2 = length(nhom2)
tb_nhom1 = mean(nhom1)
tb_nhom2 = mean(nhom2)
sd_nhom1 = sd(nhom1)
sd_nhom2 = sd(nhom2)

library(BSDA)
z.test(
x = nhom1,
y = nhom2,
mu = 0,
sigma.x = sd_nhom1,
sigma.y = sd_nhom2,
alternative = "greater",
conf.level = 1- alpha
)

# QQ plot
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
  
# Bài toán hôi quy tuyến tính bội
set.seed(1)
train_rows <- sample(rownames(data), dim(data)[1] * 0.8)
train_data <- data[train_rows, ]
test_rows <- setdiff(rownames(data), train_rows)
test_data <- data[test_rows, ]
str(train_data)
str(test_data)

# Xây dụng mô hình hồi quy tuyến tính
regression_model <- lm(Bus_Speed ~ Vertical_Segment + Lithography +
Processor_Base_Frequency + Cache + TDP + Year , data = train_data)
summary_model <- summary(regression_model)
print(summary_model)

# Loại bỏ biến khỏi mô hình
regression_check <- lm(Bus_Speed ~ Vertical_Segment + Lithography + Cache + TDP +
Year , data = train_data)
summary_check <- summary(regression_check)
print(summary_check)
regression_model_2 <- lm(Bus_Speed ~ Vertical_Segment + Cache + Year, data =
train_data)
summary_model_2 <- summary(regression_model_2)
print(summary_model_2)
anova_model <- anova(regression_model, regression_model_2)
print(anova_model)

# Kiểm tra bằng đồ thị
library(corrplot)
par(bg = "white") #Turn on
plot(lm(regression_model))

# Thực hiện dự báo
test_data$predicted_Bus_Speed <- predict(regression_model_2, newdata = test_data)

# Dự đoán giá trị Bus_Speed 2025
new_value <- data.frame(Vertical_Segment = "Desktop", Lithography = 90, Year =
2025, Processor_Base_Frequency = 3.9, Cache = 8, TDP = 90)
predict(regression_model_2, new_value, interval = "confidence")