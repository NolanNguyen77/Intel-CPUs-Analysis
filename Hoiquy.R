######### BÀI TOÁN HÔI QUY TUYẾN TÍNH BỘI #################
set.seed(1)
train_rows <- sample(1:nrow(clean_data), 0.8 * nrow(clean_data))
train_data <- clean_data[train_rows, ]
test_data <- clean_data[-train_rows, ]


str(train_data)
str(test_data)

#################### Xây dụng mô hình hồi quy tuyến tính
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