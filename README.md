# 📊 Intel CPUs Analysis

## 📑 Table of Contents
- [📌 Overview](#-overview)
- [📂 Dataset Structure](#-dataset-structure)
- [⚙️ Data Preprocessing](#-data-preprocessing)
- [📊 Statistical Analysis](#-statistical-analysis)
- [🛠️ How to Run](#-how-to-run)
- [📈 Key Findings](#-key-findings)


## 📌 Overview
This is a project for the **Probability & Statistics** course. The focus is on analyzing **Intel CPUs** to explore the relationship between technical specifications and performance.
The original dataset contains both **CPUs** and **GPUs**, but this project only analyzes **Intel CPUs**.


## 📂 Dataset Structure
The raw dataset has 2283 rows × 45 columns with fields such as:  
- `Product_Collection`: CPU product family  
- `Vertical_Segment`: Market segment  
- `Processor_Number`: CPU product code  
- `Launch_Date`: Release date  
- `Lithography`: Manufacturing process (nm)  
- `nb_of_Cores`, `nb_of_Threads`: Number of cores and threads  
- `Processor_Base_Frequency`, `Max_Turbo_Frequency`: Clock speed  
- `Cache`: Cache memory  
- `Bus_Speed`: CPU bus speed  
- `TDP`: Power consumption  
- Other features: memory support, PCIe, integrated GPU, virtualization, security…

For this project, **7 key variables** were selected:  
`Vertical_Segment`, `Lithography`, `Processor_Base_Frequency`, `Cache`, `TDP`, `Bus_Speed`, `Launch_Date`.

## ⚙️ Data Preprocessing
Preprocessing steps performed in R:  
- Handle **missing values (NA)**  
- Standardize **units**:  
  - `Lithography` (nm)  
  - `Processor_Base_Frequency` (GHz)  
  - `Cache` (MB)  
  - `TDP` (W)  
  - `Bus_Speed` (GHz)  
- Extract **Year** from `Launch_Date`  
- Convert variables into numeric / factor as needed  

## 📊 Statistical Analysis
- **Descriptive statistics**: histogram, boxplot, scatter plot, correlation matrix  
- **Inferential statistics**:  
  - One-sample estimation & hypothesis testing  
  - Two-sample mean comparison  
  - **ANOVA (one-way)**  
  - **Multiple linear regression** to predict `Processor_Base_Frequency` based on other features  

## 🛠️ How to Run
### Requirements
- **R ≥ 4.2**, **RStudio**  
- Packages: `tidyverse`, `ggplot2`, `broom`, `janitor`  

### Example: Load data in R
```r
library(tidyverse)
raw_data <- read.csv("../Intel_CPUs.csv", na.strings=c("","N/A"))

# Select 7 main variables
clean_data <- raw_data %>%
  select(Vertical_Segment, Lithography, Launch_Date,
         Processor_Base_Frequency, Cache, TDP, Bus_Speed)

# Convert Launch_Date -> Year
clean_data$Year <- as.numeric(gsub(".*’", "", clean_data$Launch_Date))
clean_data$Year <- ifelse(clean_data$Year < 18, clean_data$Year+2000, clean_data$Year+1900)
```

### Example: Linear regression in R
```r
model <- lm(Processor_Base_Frequency ~ Lithography + Cache + TDP + Bus_Speed + Year,
            data = clean_data)
summary(model)
```

## 📈 Key Findings
- **Technology trend**: smaller lithography → better frequency & efficiency.  
- **TDP vs. Base Frequency**: higher TDP CPUs usually achieve higher frequencies.  
- **Bus Speed & Cache**: significant impact on base frequency.  
- **ANOVA**: statistical differences exist between different `Vertical_Segment` categories.  

