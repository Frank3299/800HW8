############################
#ZoolOgy800 Homework Week 8#
############################

# Author: Frank
# Data: Oct-23-2025


#*********************************************************
#Instructions 
#Problem 
#Online data repositories contain a wealth of information.  However, it’s easy to go wrong when working with someone else’s data.  An important second step after you’ve figured out how to query the data you need is to conduct exploratory data analysis (EDA).  This is not hypothesis testing but an open ended exploration of characteristics and patterns in the data.  These patterns may influence your analysis and be important to understand.  For example, in a recent analysis of fisheries data in my lab, we realized that the apparent temporal patterns we saw when averaging across populations were confounded by the  fact that a large and nonrandom portion of the data ended in 2000.  So, analysis of trends after that time  were essentially being conducted on a different data set.  Other relevant changes in time series might  include the sampling intensity, locations of sampling, and time of year that sampling is conducted. 
#*********************************************************

#*********************************************************
#Objective 1 
#A. Find an online dataset that is relevant to your research focus.  We’ve used examples from GBIF and EDI.  Fine to use those, but also feel free to branch out. 
# B. Write or modify code to connect to it remotely and query the dataset.  No fair just downloading it and reading it into your workspace.
#***********************************************************

library(EDIutils)
library(readr)
library(ggplot2)
library(dplyr)
library(lubridate)
library(reshape2)


# Get the newest revision number for a data package
scope <- "knb-lter-and"      
identifier <- 5216  
revision <- list_data_package_revisions(scope, identifier, filter = "newest")
package_id <- paste(scope, identifier, revision, sep = ".")

# Downloading an individual data entity requires the entity ID
entity_names <- read_data_entity_names(package_id)
entity_id <- entity_names$entityId[
  entity_names$entityName == "Plant-pollinator interactions"
]

# Download the raw data (bytes) and parse with read_csv
raw_bytes <- read_data_entity(package_id, entity_id)
data <- read_csv(file = raw_bytes)
head(data)
print(data, n = 6, width = Inf)

# Downloading an individual data entity requires the entity ID
entity_names_1 <- read_data_entity_names(package_id)
entity_id_1 <- entity_names_1$entityId[
  entity_names_1$entityName == "Flowering plant surveys"
]

# Download the raw data (bytes) and parse with read_csv
raw_bytes_1 <- read_data_entity(package_id, entity_id_1)
flower_data <- read_csv(file = raw_bytes_1)
head(flower_data)
print(flower_data, n = 6, width = Inf)



#***********************************************************
#Object2 Conduct EDA of the data that you’ve downloaded.  I know we haven’t talked about this in class, but the basic concept is straightforward.  See the link below for some examples, but also try to think more broadly about the kinds of issues mentioned in the problem statement above.  
#https://www.epa.gov/caddis/exploratory-data-analysis 
#A. Create at least three figures or tables describing the data set 
#B. In code comments and/or figure annotations, highlight any outliers or changes/imbalances in the  dataset that might impact your interpretation of the data.  Figure annotations will likely make this easier than a comment referring to row 325,678 of your data frame, for example.
#***********************************************************


# check the data
names(data)
glimpse(data)
summary(data)

# -------------------------------
# ️Figure 1: NO_INT (number of flower visits) distribution
# -------------------------------

ggplot(data, aes(x = NO_INT)) +
  geom_histogram(binwidth = 1, fill = "skyblue", color = "black") +
  labs(title = "Distribution of Interaction Counts (NO_INT)",
       x = "Number of Interactions (NO_INT)",
       y = "Frequency") +
  theme_minimal() +
  annotate("text", x = 10, y = 100, label = "Potential outliers (NO_INT > 10)", color = "red")

max(data$NO_INT, na.rm = TRUE)

ggplot(data, aes(x = NO_INT)) +
  geom_histogram(binwidth = 1, fill = "skyblue", color = "black") +
  scale_x_log10() +
  labs(title = "Distribution of Interaction Counts (log scale)",
       x = "Number of Interactions (log10)",
       y = "Frequency") +
  theme_minimal()

# -------------------------------
# ️Figure2 : Top 10 Pollinator Species (VISSP_CODE)
# -------------------------------
top_pollinators <- data %>%
  count(VISSP_CODE, sort = TRUE) %>%
  slice_head(n = 10)

ggplot(top_pollinators, aes(x = reorder(VISSP_CODE, n), y = n)) +
  geom_col(fill = "darkgreen") +
  coord_flip() +
  labs(title = "Top 10 Most Frequent Pollinator Species",
       x = "Pollinator Code",
       y = "Observation Count") +
  theme_minimal() +
  annotate("text", x = 2, y = max(top_pollinators$n) * 0.9,
           label = "Top species dominate dataset", color = "red")

# -------------------------------
# figure3: Plant-Pollinator Interaction Heatmap
# -------------------------------
interaction_matrix <- data %>%
  count(PLTSP_CODE, VISSP_CODE) %>%
  acast(PLTSP_CODE ~ VISSP_CODE, value.var = "n", fill = 0)

heatmap(interaction_matrix,
        Rowv = NA, Colv = NA, scale = "row",
        main = "Plant-Pollinator Interaction Intensity")

#this show some species would be much more than others. 

# -------------------------------
# figure4: Yearly observation trends
# -------------------------------
data %>%
  mutate(YEAR = as.integer(YEAR)) %>%
  count(YEAR) %>%
  ggplot(aes(x = YEAR, y = n)) +
  geom_line(color = "blue") +
  geom_point() +
  labs(title = "Number of Observations per Year",
       x = "Year",
       y = "Total Observations") +
  annotate("text", x = 2015, y = max(data$NO_INT, na.rm = TRUE),
           label = "Sampling effort varies over years", color = "red")

# The observation year looks fine. After 2019, the covid could make the sampling harder. 


#**********************************************************
#*B. In code comments and/or figure annotations, highlight any outliers or changes/imbalances in the  dataset that might impact your interpretation of the data.  Figure annotations will likely make this easier than a comment referring to row 325,678 of your data frame, for example.
#**********************************************************

summary(data$NO_INT)
sd_NO_INT <- sd(data$NO_INT, na.rm = TRUE)

# 输出结果
summary(data$NO_INT)
sd_NO_INT
colSums(is.na(data))

data_clean <- data %>% filter(is.finite(NO_INT))

ggplot(data_clean, aes(y = NO_INT)) +
  geom_boxplot(fill = "lightblue") +
  labs(title = "Boxplot of NO_INT (cleaned data)")


ggplot(data, aes(y = NO_INT + 1)) +
  geom_boxplot(fill = "lightblue") +
  scale_y_log10() +
  labs(title = "Boxplot of Interaction Counts (log10 scale)",
       y = "log10(NO_INT + 1)") +
  theme_minimal()




ggplot(data_clean, aes(y = NO_INT)) +
  geom_boxplot(fill = "lightblue") +
  labs(title = "Boxplot of Interaction Counts (NO_INT)",
       y = "Number of Interactions") +
  theme_minimal() +
  annotate("text", y = max(data$NO_INT, na.rm = TRUE), x = 1.2, 
           label = paste("Max value:", max(data$NO_INT, na.rm = TRUE)), color = "red")


high_NO_INT <- data %>% 
  filter(NO_INT > 100)

# 查看结果
print(high_NO_INT, width = Inf)

#**********************************************************
#*This part can show that some data are over 50 or 100, and they are unreliable values
#**********************************************************

#I want to see if temperature have the correlation between with the insect visit. 
ggplot(data_clean, aes(x = TEMP, y = NO_INT)) +
  geom_point(alpha = 0.6, color = "blue") +        # plot image.
  geom_smooth(method = "lm", se = TRUE, color = "red") + # line mode
  labs(
    title = "Relationship between NO_INT and TEMP",
    x = "Temperature (TEMP)",
    y = "Number of Interactions (NO_INT)"
  ) +
  theme_minimal()


# I try to more too big values. 

filtered_data <- data_clean %>%
  filter(
    !is.na(NO_INT),       # 去掉 NO_INT 是 NA 的行
    !is.na(TEMP),         # 去掉 TEMP 是 NA 的行
    NO_INT <= 20          # 去掉 NO_INT > 50 的极端值
  )

# 绘制散点图 + 拟合线
ggplot(filtered_data, aes(x = TEMP, y = NO_INT)) +
  geom_point(alpha = 0.6, color = "blue") +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(
    title = "Relationship between NO_INT and TEMP (Filtered: NO_INT ≤ 50)",
    x = "Temperature (TEMP)",
    y = "Number of Interactions (NO_INT)"
  ) +
  theme_minimal()




#checking about different number of species. 
ggplot(data_clean, aes(x = VISSP_NO, y = NO_INT)) +
  geom_point(alpha = 0.6, color = "blue") +        # plot image.
  geom_smooth(method = "lm", se = TRUE, color = "red") + # line mode
  labs(
    title = "Relationship between NO_INT and TEMP",
    x = "VISSP",
    y = "Number of Interactions (NO_INT)"
  ) +
  theme_minimal()


# I try to more too big values. 

filtered_data_1 <- data_clean %>%
  filter(
    !is.na(NO_INT),       
    !is.na(VISSP_NO),   
    NO_INT <= 30         
  )

# 绘制散点图 + 拟合线
ggplot(filtered_data_1, aes(x = VISSP_NO, y = NO_INT)) +
  geom_point(alpha = 0.6, color = "blue") +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(
    title = "Relationship between NO_INT and VISSP_NO (Filtered: NO_INT ≤ 50)",
    x = "VISSP_NO",
    y = "Number of Interactions (NO_INT)"
  ) +
  theme_minimal()

# These extreme values do affect the correlation.
