# Install packages
#install.packages(c(
# "dplyr",
# "ggplot2",
# "tidyr",
#  "corrplot",
#  "scales",
#  "caret",
#  "rpart",
#  "rpart.plot",
#  "pROC",
#  "cluster",
#  "car",
#  "ROSE",
# "randomForest",
#  "glmnet",
#  "VIM",
#  "gridExtra",
#  "e1071",
#  "factoextra",
#  "tidyverse",
#  "psych",
#  "readxl"
#))

# Kept the packages as comments, Requesting to load the packages if its not installed in system.
# Load libraries
library(dplyr)
library(ggplot2)
library(tidyr)
library(corrplot)
library(scales)
library(caret)
library(rpart)
library(rpart.plot)
library(pROC)
library(cluster)
library(car)
library(ROSE)
library(randomForest)
library(glmnet)
library(VIM)
library(gridExtra)
library(e1071)
library(factoextra)
library(tidyverse)
library(psych)
library(readxl)


#######################################
###Case - 3 Consumer Behaviour
#######################################

# DATASET LOADING AND DATA PREPARATION
df <- read.csv("C:/Users/vemul/Desktop/Consumer_Data.csv", stringsAsFactors = FALSE)
#df <- read.csv("Consumer_Data.csv", stringsAsFactors = FALSE)

df$Z_CostContact <- NULL
df$Z_Revenue     <- NULL

missing_count <- colSums(is.na(df))
missing_pct   <- round(100 * missing_count / nrow(df), 2)
missing_table <- data.frame(Variable = names(missing_count), Count = missing_count, Pct = missing_pct)
print(missing_table[missing_table$Count > 0, ])

df$Income[is.na(df$Income)] <- median(df$Income, na.rm = TRUE)

zero_vars  <- c("MntWines","MntFruits","MntMeatProducts","MntFishProducts",
                "MntSweetProducts","MntGoldProds","NumDealsPurchases",
                "NumWebPurchases","NumCatalogPurchases","NumStorePurchases")
zero_count <- sapply(df[, zero_vars], function(x) sum(x == 0))
zero_pct   <- round(100 * zero_count / nrow(df), 1)
zero_table <- data.frame(Variable = names(zero_count), Zero_Count = zero_count, Zero_Pct = zero_pct)
print(zero_table)

df <- df[df$Income <= quantile(df$Income, 0.75) + 1.5 * IQR(df$Income), ]

df$Age <- 2024 - df$Year_Birth
df     <- df[df$Age <= 90, ]

df$Marital_Status[df$Marital_Status %in% c("Alone","Absurd","YOLO")] <- "Single"

df$Partnered     <- ifelse(df$Marital_Status %in% c("Married","Together"), 1, 0)
df$Education_Num <- c("Basic"=1,"2n Cycle"=2,"Graduation"=3,"Master"=4,"PhD"=5)[df$Education]

df$TotalSpend    <- df$MntWines + df$MntFruits + df$MntMeatProducts +
  df$MntFishProducts + df$MntSweetProducts + df$MntGoldProds
df$TotalPurchases <- df$NumWebPurchases + df$NumCatalogPurchases + df$NumStorePurchases
df$TotalCampaigns <- df$AcceptedCmp1 + df$AcceptedCmp2 + df$AcceptedCmp3 +
  df$AcceptedCmp4 + df$AcceptedCmp5

df$Dt_Customer    <- as.Date(df$Dt_Customer, format = "%d-%m-%Y")
df$CustomerTenure <- as.numeric(as.Date("2014-12-31") - df$Dt_Customer)
df$CatalogUser    <- ifelse(df$NumCatalogPurchases > 0, 1, 0)
df$HighRecency    <- ifelse(df$Recency >= quantile(df$Recency, 0.75), 1, 0)
df$Has_Kids       <- ifelse(df$Kidhome + df$Teenhome > 0, "Has Children", "No Children")
df$Response_Label <- ifelse(df$Response == 1, "Responded", "Did Not Respond")

print(data.frame(Rows = nrow(df), Columns = ncol(df)))
print(summary(df[, c("Age","Income","TotalSpend","Recency",
                     "MntWines","MntMeatProducts","NumCatalogPurchases",
                     "NumWebPurchases","NumStorePurchases")]))
print(table(df$Response))
print(table(df$Education))
print(table(df$Marital_Status))

# EDA AND DEMOGRAPHIC ANALYSIS

spend_by_edu <- df %>%
  group_by(Education) %>%
  summarise(n=n(), Income=round(mean(Income),0), TotalSpend=round(mean(TotalSpend),1),
            Wines=round(mean(MntWines),1), Meats=round(mean(MntMeatProducts),1), .groups="drop") %>%
  arrange(desc(TotalSpend))
print(spend_by_edu)

print(df %>% group_by(Marital_Status) %>%
        summarise(n=n(), Income=round(mean(Income),0), TotalSpend=round(mean(TotalSpend),1), .groups="drop") %>%
        arrange(desc(TotalSpend)))

ggplot(df, aes(x = Age)) +
  geom_histogram(bins = 28, fill = "steelblue", color = "white") +
  geom_vline(xintercept = mean(df$Age), linetype = "dashed", color = "navy") +
  labs(title = "Figure 1: Consumer Age Distribution", x = "Age (years)", y = "Count") +
  theme_minimal()

ggplot(df, aes(x = Income)) +
  geom_histogram(bins = 35, fill = "steelblue", color = "white") +
  geom_vline(xintercept = median(df$Income), linetype = "dashed", color = "navy") +
  scale_x_continuous(labels = dollar_format()) +
  labs(title = "Figure 2: Income Distribution", x = "Income ($)", y = "Count") +
  theme_minimal()

edu_counts <- df %>%
  count(Education) %>%
  mutate(Education = factor(Education, levels = c("Basic","2n Cycle","Graduation","Master","PhD")))
ggplot(edu_counts, aes(x = Education, y = n, fill = Education)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = n), vjust = -0.4, size = 3.5) +
  scale_fill_manual(values = c("blue","navyblue","green","orange","yellow")) +
  labs(title = "Figure 3: Education Level Distribution", y = "Count") +
  theme_minimal() + theme(legend.position = "none")

resp_counts <- df %>% count(Response_Label) %>% mutate(Pct = round(100 * n / sum(n), 1))
ggplot(resp_counts, aes(x = Response_Label, y = n, fill = Response_Label)) +
  geom_bar(stat = "identity", width = 0.5) +
  geom_text(aes(label = paste0(Pct, "%\nn=", n)), vjust = -0.3, size = 4) +
  scale_fill_manual(values = c("lightblue","navy")) +
  scale_y_continuous(limits = c(0, max(resp_counts$n) * 1.2)) +
  labs(title = "Figure 4: Campaign Response Class Distribution", x = NULL, y = "Count") +
  theme_minimal() + theme(legend.position = "none")

spend_long <- df %>%
  select(MntWines, MntMeatProducts, MntFruits, MntFishProducts, MntSweetProducts, MntGoldProds) %>%
  pivot_longer(everything(), names_to = "Category", values_to = "Amount") %>%
  mutate(Category = gsub("Mnt", "", Category))
ggplot(spend_long, aes(x = reorder(Category, -Amount, median), y = Amount, fill = Category)) +
  geom_boxplot(outlier.alpha = 0.2) +
  scale_y_continuous(labels = dollar_format()) +
  labs(title = "Figure 5: Spending Distribution by Product Category", x = "Category", y = "Amount ($)") +
  theme_minimal() + theme(legend.position = "none")

ggplot(df, aes(x = Income, y = TotalSpend, color = Has_Kids)) +
  geom_point(alpha = 0.3, size = 1) +
  scale_x_continuous(labels = dollar_format()) +
  scale_y_continuous(labels = dollar_format()) +
  scale_color_manual(values = c("Has Children" = "blue", "No Children" = "red")) +
  labs(title = "Figure 6: Income vs Total Spend by Household Structure",
       x = "Income ($)", y = "Total Spend ($)", color = NULL) +
  theme_minimal()

spend_resp <- df %>%
  group_by(Response_Label) %>%
  summarise(Wines=mean(MntWines), Meats=mean(MntMeatProducts), Fruits=mean(MntFruits),
            Fish=mean(MntFishProducts), Sweets=mean(MntSweetProducts), Gold=mean(MntGoldProds), .groups="drop") %>%
  pivot_longer(-Response_Label, names_to="Category", values_to="MeanSpend")
ggplot(spend_resp, aes(x = Category, y = MeanSpend, fill = Response_Label)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_fill_manual(values = c("lightblue","navy")) +
  scale_y_continuous(labels = dollar_format()) +
  labs(title = "Figure 7: Mean Spend - Responders vs Non-Responders",
       x = "Category", y = "Mean Spend ($)", fill = "Response") +
  theme_minimal()

channel_resp_plot <- df %>%
  group_by(Response_Label) %>%
  summarise(Web=mean(NumWebPurchases), Catalog=mean(NumCatalogPurchases),
            Store=mean(NumStorePurchases), Deals=mean(NumDealsPurchases), .groups="drop") %>%
  pivot_longer(-Response_Label, names_to="Channel", values_to="Mean")
ggplot(channel_resp_plot, aes(x = Channel, y = Mean, fill = Response_Label)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_fill_manual(values = c("lightblue","navy")) +
  labs(title = "Figure 8: Channel Purchases - Responders vs Non-Responders",
       x = "Channel", y = "Mean Purchases", fill = "Response") +
  theme_minimal()

ggplot(df, aes(x = Response_Label, y = Recency, fill = Response_Label)) +
  geom_boxplot(outlier.alpha = 0.3) +
  scale_fill_manual(values = c("lightblue","navy")) +
  labs(title = "Figure 9: Recency by Response Group", x = NULL, y = "Days Since Last Purchase") +
  theme_minimal() + theme(legend.position = "none")

cmp_rates <- df %>%
  summarise(Cmp1=mean(AcceptedCmp1)*100, Cmp2=mean(AcceptedCmp2)*100,
            Cmp3=mean(AcceptedCmp3)*100, Cmp4=mean(AcceptedCmp4)*100,
            Cmp5=mean(AcceptedCmp5)*100, Last=mean(Response)*100) %>%
  pivot_longer(everything(), names_to="Campaign", values_to="Rate")
ggplot(cmp_rates, aes(x = Campaign, y = Rate, fill = Campaign)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0(round(Rate,1),"%")), vjust = -0.4, size = 3.5) +
  scale_fill_manual(values = c("red","blue","green","navy","violet","purple")) +
  scale_y_continuous(limits = c(0, max(cmp_rates$Rate) * 1.3)) +
  labs(title = "Figure 10: Campaign Acceptance Rates", x = "Campaign", y = "Rate (%)") +
  theme_minimal() + theme(legend.position = "none")

# PREDICTOR ANALYSIS AND RELEVANCY

num_cols <- sapply(df, is.numeric)
cor_mat  <- cor(df[, num_cols], df$Response, use = "complete.obs")
exclude  <- c("Response","ID","Year_Birth","Education_Num","Partnered",
              "TotalCampaigns","TotalPurchases","CustomerTenure")
cor_resp <- data.frame(Variable = rownames(cor_mat), r = round(cor_mat[,1], 4)) %>%
  filter(!Variable %in% exclude) %>% arrange(desc(abs(r)))
print(cor_resp)

cor_spend <- data.frame(Variable = rownames(cor_mat),
                        r = round(cor(df[, num_cols], df$TotalSpend, use = "complete.obs")[,1], 4)) %>%
  filter(!Variable %in% c("TotalSpend","Response","ID","Year_Birth")) %>% arrange(desc(abs(r)))
print(cor_spend)

print(df %>% group_by(TotalCampaigns) %>%
        summarise(n=n(), Responded=sum(Response), Response_Rate=round(100*mean(Response),1), .groups="drop"))

print(df %>% group_by(Response_Label) %>%
        summarise(n=n(), Income=round(mean(Income),0), Age=round(mean(Age),1),
                  Wines=round(mean(MntWines),1), Meats=round(mean(MntMeatProducts),1),
                  TotalSpend=round(mean(TotalSpend),1), Catalog=round(mean(NumCatalogPurchases),2),
                  Recency=round(mean(Recency),1), .groups="drop"))

cor_plot_df <- cor_resp %>% mutate(Direction = ifelse(r > 0, "Positive", "Negative"))
ggplot(cor_plot_df, aes(x = reorder(Variable, r), y = r, fill = Direction)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  geom_hline(yintercept = 0) +
  scale_fill_manual(values = c(Positive = "steelblue", Negative = "firebrick")) +
  labs(title = "Figure 11: Variable Correlation with Response", x = NULL, y = "Pearson r") +
  theme_minimal() + theme(legend.position = "bottom")

hmap_vars <- c("MntWines","MntMeatProducts","MntFruits","MntFishProducts",
               "MntSweetProducts","MntGoldProds","NumWebPurchases",
               "NumCatalogPurchases","NumStorePurchases","Income","Recency","Response")
corrplot(cor(df[, hmap_vars], use = "complete.obs"),
         method="color", type="upper", addCoef.col="black",
         number.cex=0.6, tl.cex=0.75, tl.col="black",
         col=colorRampPalette(c("firebrick","white","navy"))(200),
         title="Figure 12: Correlation Heatmap", mar=c(0,0,2,0))

# DIMENSION REDUCTION

print(data.frame(
  Raw_Variables = c("Year_Birth","6 Mnt* spending columns","3 channel count columns",
                    "5 campaign binary flags","Dt_Customer","NumCatalogPurchases (26% zeros)","Recency"),
  Derived       = c("Age","TotalSpend","TotalPurchases","TotalCampaigns",
                    "CustomerTenure","CatalogUser (binary)","HighRecency (binary)"),
  Columns_Saved = c(1,6,3,5,1,1,1)))

# DATA ENGINEERING AND TRANSFORMATION

df$log_MntWines         <- log1p(df$MntWines)
df$log_MntFruits        <- log1p(df$MntFruits)
df$log_MntMeatProducts  <- log1p(df$MntMeatProducts)
df$log_MntFishProducts  <- log1p(df$MntFishProducts)
df$log_MntSweetProducts <- log1p(df$MntSweetProducts)
df$log_MntGoldProds     <- log1p(df$MntGoldProds)
df$log_TotalSpend       <- log1p(df$TotalSpend)
df$log_Income           <- log1p(df$Income)

print(summary(df[, c("log_MntWines","log_MntMeatProducts","log_TotalSpend","log_Income")]))

# DATA PARTITIONING

set.seed(123)
df$Response <- as.factor(df$Response)

train_idx  <- createDataPartition(df$Response, p = 0.70, list = FALSE)
train_data <- df[train_idx, ]
test_data  <- df[-train_idx, ]

print(round(prop.table(table(train_data$Response)) * 100, 1))
print(round(prop.table(table(test_data$Response)) * 100, 1))

rose_vars <- c("AcceptedCmp5","AcceptedCmp1","AcceptedCmp3","MntMeatProducts","MntWines",
               "NumCatalogPurchases","Recency","CatalogUser","AcceptedCmp4","Income",
               "AcceptedCmp2","Teenhome","NumWebPurchases","MntGoldProds","HighRecency",
               "MntFruits","MntSweetProducts","MntFishProducts","Kidhome","Response")
train_balanced <- ROSE(Response ~ ., data = train_data[, rose_vars], seed = 123)$data
print(round(prop.table(table(train_balanced$Response)) * 100, 1))

cluster_vars <- c("MntWines","MntMeatProducts","MntFruits","MntFishProducts",
                  "MntSweetProducts","MntGoldProds","NumWebPurchases",
                  "NumCatalogPurchases","NumStorePurchases","Recency","NumDealsPurchases")
df_scaled <- as.data.frame(scale(df[, cluster_vars]))

# CONSUMER SEGMENTATION

set.seed(42)
wss <- sapply(1:10, function(k) kmeans(df_scaled, centers=k, nstart=25, iter.max=100)$tot.withinss)
ggplot(data.frame(k=1:10, WSS=wss), aes(x=k, y=WSS)) +
  geom_line(color="steelblue", linewidth=1.2) + geom_point(color="navy", size=3) +
  scale_x_continuous(breaks=1:10) +
  labs(title="Figure 13: Elbow Method - Optimal Number of Clusters", x="k", y="Within-Cluster SS") +
  theme_minimal()

set.seed(42)
sil_scores <- sapply(2:8, function(k) {
  km <- kmeans(df_scaled, centers=k, nstart=25, iter.max=100)
  mean(silhouette(km$cluster, dist(df_scaled))[, 3])
})
sil_df <- data.frame(k=2:8, Silhouette=round(sil_scores, 4))
best_k <- sil_df$k[which.max(sil_df$Silhouette)]
print(sil_df)

set.seed(42)
km_model   <- kmeans(df_scaled, centers=best_k, nstart=25, iter.max=100)
df$Segment <- as.factor(km_model$cluster)

seg_profile <- df %>%
  group_by(Segment) %>%
  summarise(n=n(), Age=round(mean(Age),1), Income=round(mean(Income),0),
            TotalSpend=round(mean(TotalSpend),1), Wines=round(mean(MntWines),1),
            Meats=round(mean(MntMeatProducts),1), Web=round(mean(NumWebPurchases),2),
            Catalog=round(mean(NumCatalogPurchases),2), Store=round(mean(NumStorePurchases),2),
            Recency=round(mean(Recency),1),
            Resp_Rate=round(100*mean(as.numeric(as.character(Response))),1), .groups="drop")
print(seg_profile)

ggplot(df, aes(x=TotalSpend, y=Income, color=Segment)) +
  geom_point(alpha=0.4, size=1.2) +
  scale_x_continuous(labels=dollar_format()) + scale_y_continuous(labels=dollar_format()) +
  labs(title="Figure 14: Consumer Segments - Income vs Total Spend") + theme_minimal()

resp_by_seg <- df %>%
  group_by(Segment) %>%
  summarise(n=n(), Response_Rate=round(100*mean(as.numeric(as.character(Response))),1),
            Avg_Income=round(mean(Income),0), Avg_Spend=round(mean(TotalSpend),1), .groups="drop") %>%
  arrange(desc(Response_Rate))
print(resp_by_seg)

ggplot(resp_by_seg, aes(x = reorder(Segment, Response_Rate), y = Response_Rate, fill = Segment)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0(Response_Rate, "%")), hjust = -0.2, size = 3.5) +
  coord_flip() +
  scale_y_continuous(limits = c(0, max(resp_by_seg$Response_Rate) * 1.3)) +
  labs(title = "Figure 15: Campaign Response Rate by Segment", x = "Segment", y = "Response Rate (%)") +
  theme_minimal() + theme(legend.position = "none")

# CAMPAIGN RESPONSE ANALYSIS

df$Income_Group <- cut(df$Income, breaks=c(0,35000,55000,75000,Inf),
                       labels=c("Low <35K","Mid 35-55K","Upper-Mid 55-75K","High 75K+"))
print(df %>% group_by(Income_Group) %>%
        summarise(n=n(), Response_Rate=round(100*mean(as.numeric(as.character(Response))),1),
                  Avg_Spend=round(mean(TotalSpend),1), .groups="drop"))

print(df %>% group_by(Has_Kids) %>%
        summarise(n=n(), Response_Rate=round(100*mean(as.numeric(as.character(Response))),1),
                  Avg_Spend=round(mean(TotalSpend),1), .groups="drop"))

print(df %>% group_by(TotalCampaigns) %>%
        summarise(n=n(), Response_Rate=round(100*mean(as.numeric(as.character(Response))),1), .groups="drop"))

# CHANNEL EFFECTIVENESS BY SEGMENT

channel_by_seg <- df %>%
  group_by(Segment) %>%
  summarise(Web=round(mean(NumWebPurchases),2), Catalog=round(mean(NumCatalogPurchases),2),
            Store=round(mean(NumStorePurchases),2), Deals=round(mean(NumDealsPurchases),2), .groups="drop")
print(channel_by_seg)

channel_seg_long <- channel_by_seg %>%
  pivot_longer(-Segment, names_to = "Channel", values_to = "Mean")
ggplot(channel_seg_long, aes(x = Segment, y = Mean, fill = Channel)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_fill_manual(values = c("red","navy","blue","violet")) +
  labs(title = "Figure 16: Channel Usage by Consumer Segment",
       x = "Segment", y = "Mean Purchases", fill = "Channel") +
  theme_minimal()

print(data.frame(
  Channel     = c("NumWebPurchases","NumCatalogPurchases","NumStorePurchases","NumDealsPurchases"),
  Correlation = round(cor_mat[c("NumWebPurchases","NumCatalogPurchases",
                                "NumStorePurchases","NumDealsPurchases"), 1], 4)))

# VARIABLE SELECTION PER MODEL

logit_vars <- c("AcceptedCmp5","AcceptedCmp1","AcceptedCmp3","MntMeatProducts","MntWines",
                "NumCatalogPurchases","Recency","CatalogUser","AcceptedCmp4","Income",
                "AcceptedCmp2","Teenhome","NumWebPurchases","MntGoldProds","HighRecency",
                "MntFruits","MntSweetProducts","MntFishProducts","Kidhome")
tree_vars  <- logit_vars
rf_vars    <- logit_vars

reg_vars <- c("log_Income","log_MntWines","log_MntMeatProducts","log_MntFruits",
              "log_MntFishProducts","log_MntSweetProducts","log_MntGoldProds",
              "NumCatalogPurchases","NumStorePurchases","NumWebPurchases",
              "Kidhome","Teenhome","Education_Num")

print(data.frame(Model=c("Logistic Regression","Decision Tree","Random Forest","MLR/LASSO","K-Means"),
                 N_Variables=c(length(logit_vars),length(tree_vars),length(rf_vars),
                               length(reg_vars),length(cluster_vars))))

logit_f <- as.formula(paste("Response ~", paste(logit_vars, collapse="+")))
tree_f  <- as.formula(paste("Response ~", paste(tree_vars,  collapse="+")))
rf_f    <- as.formula(paste("Response ~", paste(rf_vars,    collapse="+")))
reg_f   <- as.formula(paste("log_TotalSpend ~", paste(reg_vars, collapse="+")))

print(cor_resp %>% filter(r > 0) %>% head(8))
print(cor_spend %>% head(8))

baseline_preds <- as.factor(rep(0, nrow(test_data)))
baseline_cm    <- confusionMatrix(baseline_preds, test_data$Response, positive="1")
print(data.frame(Model="Baseline - Predict All Non-Responders",
                 Accuracy=round(baseline_cm$overall["Accuracy"],4), Recall=0, F1=0,
                 Note="High accuracy but catches zero actual responders"))

logit_unbal       <- glm(logit_f, data=train_data[, c(logit_vars,"Response")], family=binomial)
logit_unbal_probs <- predict(logit_unbal, newdata=test_data, type="response")
logit_unbal_preds <- as.factor(ifelse(logit_unbal_probs >= 0.5, 1, 0))
logit_unbal_cm    <- confusionMatrix(logit_unbal_preds, test_data$Response, positive="1")
print(data.frame(Model="Logistic Regression - Unbalanced Training",
                 Accuracy=round(logit_unbal_cm$overall["Accuracy"],4),
                 Recall=round(logit_unbal_cm$byClass["Recall"],4),
                 F1=round(logit_unbal_cm$byClass["F1"],4)))

logit_model <- glm(logit_f, data=train_balanced, family=binomial)
logit_probs <- predict(logit_model, newdata=test_data, type="response")
logit_preds <- as.factor(ifelse(logit_probs >= 0.5, 1, 0))
logit_cm    <- confusionMatrix(logit_preds, test_data$Response, positive="1")
logit_roc   <- roc(as.numeric(as.character(test_data$Response)), logit_probs, quiet=TRUE)
print(summary(logit_model))
print(logit_cm)

cv_ctrl           <- trainControl(method="cv", number=5, classProbs=TRUE, summaryFunction=twoClassSummary)
train_cv          <- train_balanced
train_cv$Response <- factor(ifelse(train_cv$Response==1,"Yes","No"), levels=c("No","Yes"))
logit_cv          <- train(logit_f, data=train_cv, method="glm", family="binomial",
                           trControl=cv_ctrl, metric="ROC")
print(data.frame(Model="Logistic Regression - 5-Fold CV",
                 CV_AUC=round(logit_cv$results$ROC,4),
                 CV_Sens=round(logit_cv$results$Sens,4),
                 CV_Spec=round(logit_cv$results$Spec,4)))

tree_model <- rpart(tree_f, data=train_balanced, method="class",
                    control=rpart.control(cp=0.01, minsplit=20, maxdepth=5))
tree_probs <- predict(tree_model, newdata=test_data, type="prob")[,"1"]
tree_preds <- as.factor(ifelse(tree_probs >= 0.5, 1, 0))
tree_cm    <- confusionMatrix(tree_preds, test_data$Response, positive="1")
tree_roc   <- roc(as.numeric(as.character(test_data$Response)), tree_probs, quiet=TRUE)
rpart.plot(tree_model, type=4, extra=104, fallen.leaves=TRUE,
           main="Figure 17: Decision Tree - Campaign Response", cex=0.7)
print(tree_cm)

set.seed(42)
train_balanced$Response <- as.factor(train_balanced$Response)
rf_model <- randomForest(rf_f, data=train_balanced,
                         ntree=500, mtry=floor(sqrt(length(rf_vars))), importance=TRUE)
rf_probs <- predict(rf_model, newdata=test_data, type="prob")[,"1"]
rf_preds <- as.factor(ifelse(rf_probs >= 0.5, 1, 0))
rf_cm    <- confusionMatrix(rf_preds, test_data$Response, positive="1")
rf_roc   <- roc(as.numeric(as.character(test_data$Response)), rf_probs, quiet=TRUE)
print(rf_cm)

rf_imp <- data.frame(Variable=rownames(importance(rf_model)),
                     MeanDecGini=round(importance(rf_model)[,"MeanDecreaseGini"],2)) %>%
  arrange(desc(MeanDecGini))
print(rf_imp)

ggplot(rf_imp, aes(x=reorder(Variable, MeanDecGini), y=MeanDecGini)) +
  geom_bar(stat="identity", fill="steelblue") + coord_flip() +
  labs(title="Figure 18: Random Forest - Variable Importance (Mean Decrease Gini)",
       x=NULL, y="Mean Decrease Gini") +
  theme_minimal()

plot(logit_roc, col="steelblue", lwd=2, main="Figure 19: ROC Curves - All Classification Models")
plot(tree_roc,  col="firebrick", lwd=2, add=TRUE)
plot(rf_roc,    col="darkgreen", lwd=2, add=TRUE)
abline(a=0, b=1, lty=2, col="gray")
legend("bottomright",
       legend=c(paste("Logistic AUC=", round(auc(logit_roc),3)),
                paste("Tree AUC=",     round(auc(tree_roc),3)),
                paste("RF AUC=",       round(auc(rf_roc),3))),
       col=c("steelblue","firebrick","darkgreen"), lwd=2)

all_aucs        <- c(auc(logit_roc), auc(tree_roc), auc(rf_roc))
best_classifier <- c("Logistic Regression","Decision Tree","Random Forest")[which.max(all_aucs)]
best_probs_raw  <- list(logit_probs, tree_probs, rf_probs)[[which.max(all_aucs)]]

thresholds <- seq(0.1, 0.9, by=0.01)
f1_scores  <- sapply(thresholds, function(t) {
  preds <- as.factor(ifelse(best_probs_raw >= t, 1, 0))
  confusionMatrix(preds, test_data$Response, positive="1")$byClass["F1"]
})
best_thresh <- thresholds[which.max(f1_scores)]
print(data.frame(Best_Threshold=best_thresh, Best_F1=round(max(f1_scores, na.rm=TRUE),4)))

ggplot(data.frame(Threshold=thresholds, F1=f1_scores), aes(x=Threshold, y=F1)) +
  geom_line(color="steelblue", linewidth=1.2) +
  geom_vline(xintercept=best_thresh, linetype="dashed", color="firebrick", linewidth=1) +
  annotate("text", x=best_thresh+0.04, y=min(f1_scores, na.rm=TRUE),
           label=paste0("Best = ", best_thresh), color="firebrick", size=3.5) +
  labs(title="Figure 20: Threshold Tuning - F1 Score vs Decision Threshold",
       x="Threshold", y="F1 Score") + theme_minimal()

final_preds <- as.factor(ifelse(best_probs_raw >= best_thresh, 1, 0))
final_cm    <- confusionMatrix(final_preds, test_data$Response, positive="1")
final_roc   <- roc(as.numeric(as.character(test_data$Response)), best_probs_raw, quiet=TRUE)
print(final_cm)

if (best_classifier == "Logistic Regression") {
  df$Response_Prob <- predict(logit_model, newdata=df, type="response")
} else if (best_classifier == "Decision Tree") {
  df$Response_Prob <- predict(tree_model, newdata=df, type="prob")[,"1"]
} else {
  df$Response_Prob <- predict(rf_model, newdata=df, type="prob")[,"1"]
}
df$Priority_Target <- ifelse(df$Response_Prob >= best_thresh, 1, 0)

# ABLATION ANALYSIS

# Classification models trained without AcceptedCmp variables
# Quantifies how much the models depend on campaign history vs behavioral variables alone
ablation_vars <- c("MntMeatProducts","MntWines","NumCatalogPurchases","Recency",
                   "CatalogUser","Income","Teenhome","NumWebPurchases","MntGoldProds",
                   "HighRecency","MntFruits","MntSweetProducts","MntFishProducts","Kidhome")
ablation_f <- as.formula(paste("Response ~", paste(ablation_vars, collapse="+")))

logit_abl       <- glm(ablation_f, data=train_balanced[, c(ablation_vars,"Response")], family=binomial)
logit_abl_probs <- predict(logit_abl, newdata=test_data, type="response")
logit_abl_preds <- as.factor(ifelse(logit_abl_probs >= 0.5, 1, 0))
logit_abl_cm    <- confusionMatrix(logit_abl_preds, test_data$Response, positive="1")
logit_abl_roc   <- roc(as.numeric(as.character(test_data$Response)), logit_abl_probs, quiet=TRUE)

set.seed(42)
rf_abl       <- randomForest(ablation_f, data=train_balanced[, c(ablation_vars,"Response")],
                             ntree=500, mtry=floor(sqrt(length(ablation_vars))), importance=TRUE)
rf_abl_probs <- predict(rf_abl, newdata=test_data, type="prob")[,"1"]
rf_abl_preds <- as.factor(ifelse(rf_abl_probs >= 0.5, 1, 0))
rf_abl_cm    <- confusionMatrix(rf_abl_preds, test_data$Response, positive="1")
rf_abl_roc   <- roc(as.numeric(as.character(test_data$Response)), rf_abl_probs, quiet=TRUE)

ablation_results <- data.frame(
  Model    = c("Logistic Regression - Full (with AcceptedCmp)",
               "Logistic Regression - No Campaign History",
               "Random Forest - Full (with AcceptedCmp)",
               "Random Forest - No Campaign History"),
  AUC_ROC  = round(c(auc(logit_roc), auc(logit_abl_roc), auc(rf_roc), auc(rf_abl_roc)), 4),
  Recall   = round(c(logit_cm$byClass["Recall"], logit_abl_cm$byClass["Recall"],
                     rf_cm$byClass["Recall"],    rf_abl_cm$byClass["Recall"]), 4),
  F1       = round(c(logit_cm$byClass["F1"], logit_abl_cm$byClass["F1"],
                     rf_cm$byClass["F1"],    rf_abl_cm$byClass["F1"]), 4))
print(ablation_results)

print(data.frame(
  Model           = c("Logistic Regression","Random Forest"),
  AUC_With_Cmp    = round(c(auc(logit_roc), auc(rf_roc)), 4),
  AUC_Without_Cmp = round(c(auc(logit_abl_roc), auc(rf_abl_roc)), 4),
  AUC_Drop        = round(c(auc(logit_roc) - auc(logit_abl_roc),
                            auc(rf_roc)    - auc(rf_abl_roc)), 4)))

rf_abl_imp <- data.frame(Variable=rownames(importance(rf_abl)),
                         MeanDecGini=round(importance(rf_abl)[,"MeanDecreaseGini"],2)) %>%
  arrange(desc(MeanDecGini))
print(rf_abl_imp)

ggplot(rf_abl_imp, aes(x=reorder(Variable, MeanDecGini), y=MeanDecGini)) +
  geom_bar(stat="identity", fill="steelblue") + coord_flip() +
  labs(title="Figure 21: Ablation RF Variable Importance - No Campaign History",
       x=NULL, y="Mean Decrease Gini") +
  theme_minimal()

plot(logit_roc,     col="steelblue", lwd=2, main="Figure 22: ROC - Full vs Ablation Models")
plot(logit_abl_roc, col="steelblue", lwd=2, lty=2, add=TRUE)
plot(rf_roc,        col="darkgreen", lwd=2, add=TRUE)
plot(rf_abl_roc,    col="darkgreen", lwd=2, lty=2, add=TRUE)
abline(a=0, b=1, lty=2, col="gray")
legend("bottomright",
       legend=c(paste("Logistic Full AUC=",   round(auc(logit_roc),3)),
                paste("Logistic No Cmp AUC=", round(auc(logit_abl_roc),3)),
                paste("RF Full AUC=",          round(auc(rf_roc),3)),
                paste("RF No Cmp AUC=",        round(auc(rf_abl_roc),3))),
       col=c("steelblue","steelblue","darkgreen","darkgreen"),
       lty=c(1,2,1,2), lwd=2)

# REGRESSION MODEL

train_reg          <- train_data
test_reg           <- test_data
train_reg$Response <- as.numeric(as.character(train_reg$Response))
test_reg$Response  <- as.numeric(as.character(test_reg$Response))

reg_model <- lm(reg_f, data=train_reg)
ols_preds <- expm1(predict(reg_model, newdata=test_reg))
actual    <- test_reg$TotalSpend
ols_rmse  <- sqrt(mean((actual - ols_preds)^2))
ols_r2    <- 1 - sum((actual - ols_preds)^2) / sum((actual - mean(actual))^2)

X_train <- model.matrix(reg_f, data=train_reg)[, -1]
y_train <- train_reg$log_TotalSpend
X_test  <- model.matrix(reg_f, data=test_reg)[, -1]

set.seed(42)
lasso_cv    <- cv.glmnet(X_train, y_train, alpha=1, nfolds=5)
best_lambda <- lasso_cv$lambda.min

plot(lasso_cv, main="LASSO Cross-Validation - Lambda Selection")

lasso_model <- glmnet(X_train, y_train, alpha=1, lambda=best_lambda)
lasso_preds <- expm1(as.vector(predict(lasso_model, s=best_lambda, newx=X_test)))
lasso_rmse  <- sqrt(mean((actual - lasso_preds)^2))
lasso_r2    <- 1 - sum((actual - lasso_preds)^2) / sum((actual - mean(actual))^2)

lasso_coef_df <- data.frame(Variable=rownames(coef(lasso_model)),
                            Coefficient=round(as.matrix(coef(lasso_model))[,1],6)) %>%
  filter(Variable != "(Intercept)") %>% arrange(desc(abs(Coefficient)))
print(lasso_coef_df)

print(data.frame(Model=c("OLS (Multiple Linear Regression)","LASSO Regression"),
                 RMSE=round(c(ols_rmse, lasso_rmse),2),
                 R2=round(c(ols_r2, lasso_r2),4)))

rmse <- lasso_rmse
r2   <- lasso_r2

X_all              <- model.matrix(reg_f, data=df)[, -1]
df$Predicted_Spend <- expm1(as.vector(predict(lasso_model, s=best_lambda, newx=X_all)))

ggplot(data.frame(Actual=actual, Predicted=lasso_preds), aes(x=Actual, y=Predicted)) +
  geom_point(alpha=0.3, color="steelblue", size=1) +
  geom_abline(intercept=0, slope=1, color="firebrick", linewidth=1) +
  scale_x_continuous(labels=dollar_format()) + scale_y_continuous(labels=dollar_format()) +
  labs(title="Figure 23: LASSO - Actual vs Predicted TotalSpend",
       x="Actual ($)", y="Predicted ($)") + theme_minimal()

# ALTERNATIVE REGRESSION - SpendPerPurchase

# Predicts spending intensity per transaction using only demographics and channel variables
# Avoids predicting TotalSpend from its own Mnt* subcomponents
df$SpendPerPurchase        <- ifelse(df$TotalPurchases > 0,
                                     round(df$TotalSpend / df$TotalPurchases, 2), 0)
train_reg$SpendPerPurchase <- ifelse(train_reg$TotalPurchases > 0,
                                     train_reg$TotalSpend / train_reg$TotalPurchases, 0)
test_reg$SpendPerPurchase  <- ifelse(test_reg$TotalPurchases > 0,
                                     test_reg$TotalSpend / test_reg$TotalPurchases, 0)

train_reg$log_SpendPerPurchase <- log1p(train_reg$SpendPerPurchase)
test_reg$log_SpendPerPurchase  <- log1p(test_reg$SpendPerPurchase)

spp_vars <- c("log_Income","NumCatalogPurchases","NumWebPurchases","NumStorePurchases",
              "Kidhome","Teenhome","Education_Num","Recency","Age")
spp_f    <- as.formula(paste("log_SpendPerPurchase ~", paste(spp_vars, collapse="+")))

X_train_spp <- model.matrix(spp_f, data=train_reg)[, -1]
y_train_spp <- train_reg$log_SpendPerPurchase
X_test_spp  <- model.matrix(spp_f, data=test_reg)[, -1]

set.seed(42)
lasso_spp  <- cv.glmnet(X_train_spp, y_train_spp, alpha=1, nfolds=5)
spp_preds  <- expm1(as.vector(predict(lasso_spp, s=lasso_spp$lambda.min, newx=X_test_spp)))
spp_rmse   <- round(sqrt(mean((test_reg$SpendPerPurchase - spp_preds)^2)), 2)
spp_r2     <- round(1 - sum((test_reg$SpendPerPurchase - spp_preds)^2) /
                      sum((test_reg$SpendPerPurchase - mean(test_reg$SpendPerPurchase))^2), 4)

spp_coef_df <- data.frame(Variable=rownames(coef(lasso_spp, s=lasso_spp$lambda.min)),
                          Coefficient=round(as.matrix(coef(lasso_spp, s=lasso_spp$lambda.min))[,1],6)) %>%
  filter(Variable != "(Intercept)") %>% arrange(desc(abs(Coefficient)))
print(spp_coef_df)

print(data.frame(
  Model = c("LASSO - TotalSpend (Mnt* subcomponents as predictors)",
            "LASSO - SpendPerPurchase (demographics and channels only)"),
  RMSE  = c(paste0("$", round(lasso_rmse, 2)), paste0("$", spp_rmse)),
  R2    = c(round(lasso_r2, 4), spp_r2)))

ggplot(data.frame(Actual=test_reg$SpendPerPurchase, Predicted=spp_preds),
       aes(x=Actual, y=Predicted)) +
  geom_point(alpha=0.3, color="darkgreen", size=1) +
  geom_abline(intercept=0, slope=1, color="firebrick", linewidth=1) +
  scale_x_continuous(labels=dollar_format()) + scale_y_continuous(labels=dollar_format()) +
  labs(title="Figure 24: LASSO - Actual vs Predicted SpendPerPurchase",
       x="Actual ($)", y="Predicted ($)") + theme_minimal()

# MODEL EVALUATION

class_results <- data.frame(
  Model    = c("Baseline (All Non-Responders)","Logistic Regression - Unbalanced",
               "Logistic Regression - ROSE Balanced","Decision Tree - ROSE Balanced",
               "Random Forest - ROSE Balanced",
               paste0(best_classifier," - Tuned Threshold (",best_thresh,")")),
  AUC_ROC  = round(c(0.5,
                     auc(roc(as.numeric(as.character(test_data$Response)),logit_unbal_probs,quiet=TRUE)),
                     auc(logit_roc), auc(tree_roc), auc(rf_roc), auc(final_roc)),4),
  Accuracy = round(c(baseline_cm$overall["Accuracy"], logit_unbal_cm$overall["Accuracy"],
                     logit_cm$overall["Accuracy"],    tree_cm$overall["Accuracy"],
                     rf_cm$overall["Accuracy"],       final_cm$overall["Accuracy"]),4),
  Recall   = round(c(0, logit_unbal_cm$byClass["Recall"], logit_cm$byClass["Recall"],
                     tree_cm$byClass["Recall"],            rf_cm$byClass["Recall"],
                     final_cm$byClass["Recall"]),4),
  F1       = round(c(0, logit_unbal_cm$byClass["F1"], logit_cm$byClass["F1"],
                     tree_cm$byClass["F1"],            rf_cm$byClass["F1"],
                     final_cm$byClass["F1"]),4))
print(class_results)

print(data.frame(
  Model = c("OLS - Multiple Linear Regression","LASSO - TotalSpend",
            "LASSO - SpendPerPurchase"),
  RMSE  = c(round(ols_rmse,2), round(lasso_rmse,2), spp_rmse),
  R2    = c(round(ols_r2,4),   round(lasso_r2,4),   spp_r2)))

print(vif(reg_model))

par(mfrow=c(2,2)); plot(reg_model, which=c(1,2,3,5), cex=0.5); par(mfrow=c(1,1))

final_sil <- silhouette(km_model$cluster, dist(df_scaled))
avg_sil   <- round(mean(final_sil[,3]),4)
plot(final_sil, col=1:best_k, border=NA, main=paste("Figure 25: Silhouette Plot - K =", best_k))
print(data.frame(Avg_Silhouette=avg_sil))

# LIFT CHART AND EXPECTED PROFIT CURVE

test_lift <- data.frame(
  actual = as.numeric(as.character(test_data$Response)),
  prob   = best_probs_raw) %>%
  arrange(desc(prob)) %>%
  mutate(cumulative_n    = row_number(),
         cumulative_resp = cumsum(actual))

lift_df <- test_lift %>%
  mutate(decile = ntile(desc(prob), 10)) %>%
  group_by(decile) %>%
  summarise(n_consumers  = n(),
            n_responders = sum(actual), .groups="drop") %>%
  arrange(decile) %>%
  mutate(cum_consumers  = cumsum(n_consumers),
         cum_responders = cumsum(n_responders),
         cum_pct        = round(100 * cum_consumers / nrow(test_data), 1),
         cum_resp_rate  = round(100 * cum_responders / cum_consumers, 1),
         baseline_rate  = round(100 * sum(as.numeric(as.character(test_data$Response))) / nrow(test_data), 1),
         lift           = round(cum_resp_rate / baseline_rate, 2))
print(lift_df)

ggplot(lift_df, aes(x = cum_pct, y = lift)) +
  geom_line(color = "steelblue", linewidth = 1.4) +
  geom_point(color = "navy", size = 3) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "firebrick") +
  geom_text(aes(label = paste0(lift, "x")), vjust = -0.8, size = 3.2) +
  scale_x_continuous(breaks = seq(10, 100, 10)) +
  labs(title = "Figure 26: Cumulative Lift Chart - Model vs Random Targeting",
       x = "Percentage of Consumers Contacted (%)",
       y = "Lift vs Random Baseline") +
  theme_minimal()

# Expected profit uses Z_CostContact = 3 and assumes 20% margin on mean spend
contact_cost <- 3
margin_rate  <- 0.20
mean_spend   <- mean(test_data$TotalSpend)

profit_df <- lift_df %>%
  mutate(total_cost       = cum_consumers * contact_cost,
         expected_revenue = cum_responders * mean_spend * margin_rate,
         expected_profit  = round(expected_revenue - total_cost, 2))
print(profit_df[, c("cum_pct","cum_consumers","cum_responders","expected_profit")])

ggplot(profit_df, aes(x = cum_pct, y = expected_profit)) +
  geom_line(color = "darkgreen", linewidth = 1.4) +
  geom_point(color = "darkgreen", size = 3) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "firebrick") +
  geom_text(aes(label = paste0("$", round(expected_profit))), vjust = -0.8, size = 3) +
  scale_x_continuous(breaks = seq(10, 100, 10)) +
  scale_y_continuous(labels = dollar_format()) +
  labs(title = "Figure 27: Expected Profit Curve by Contact Percentage",
       x = "Percentage of Consumers Contacted (%)",
       y = "Expected Profit ($)") +
  theme_minimal()

# MARKETING STRATEGY AND SEGMENT RECOMMENDATIONS

df$Marketing_Score <- round((df$Response_Prob * 0.6) +
                              (df$Predicted_Spend / max(df$Predicted_Spend) * 0.4), 4)

df$Tier <- cut(df$Marketing_Score,
               breaks=quantile(df$Marketing_Score, c(0,0.70,0.90,1.0)),
               labels=c("Standard","Priority","Premium"), include.lowest=TRUE)

print(df %>% group_by(Tier) %>%
        summarise(n=n(), Avg_Resp_Prob=round(mean(Response_Prob),3),
                  Avg_Pred_Spend=round(mean(Predicted_Spend),1),
                  Avg_Income=round(mean(Income),0),
                  Pct_CatalogUser=round(100*mean(CatalogUser),1), .groups="drop"))

ggplot(df %>% count(Tier), aes(x=Tier, y=n, fill=Tier)) +
  geom_bar(stat="identity") +
  geom_text(aes(label=n), vjust=-0.4, size=4) +
  scale_fill_manual(values=c("lightblue","steelblue","navy")) +
  labs(title="Figure 28: Consumer Marketing Tier Distribution",
       x="Marketing Tier", y="Number of Consumers") +
  theme_minimal() + theme(legend.position="none")

seg_recommendations <- seg_profile %>%
  mutate(
    Segment_Type = case_when(
      TotalSpend >= quantile(seg_profile$TotalSpend, 0.67) ~ "High Value",
      TotalSpend >= quantile(seg_profile$TotalSpend, 0.33) ~ "Mid Value",
      TRUE ~ "Low Value"),
    Best_Channel = case_when(
      Catalog >= 3 ~ "Catalog", Web >= 4 ~ "Web", TRUE ~ "In-Store"),
    Recommended_Offer = case_when(
      Resp_Rate >= 20 & TotalSpend >= 800 ~ "Premium campaign - wines and meats bundle",
      Resp_Rate >= 15 & TotalSpend >= 400 ~ "Mid-tier campaign - catalog with discount",
      Resp_Rate >= 10                     ~ "Reactivation offer - deal or promotion",
      TRUE                                ~ "Low priority - monitor only")) %>%
  select(Segment, n, Income, TotalSpend, Resp_Rate, Segment_Type, Best_Channel, Recommended_Offer)
print(seg_recommendations)

print(data.frame(
  Area   = c("Campaign Response Rate","Consumers in Dataset","Best Classifier",
             "Best Classifier AUC-ROC","Ablation AUC (No Campaign History)",
             "Tuned Threshold","Tuned F1 Score",
             "LASSO TotalSpend RMSE","LASSO TotalSpend R2",
             "LASSO SpendPerPurchase R2",
             "Lift at Top 10%","Segments Found","Premium Tier","Priority Tier",
             "Top Response Predictor","Top Channel"),
  Result = c(paste0(round(100*mean(as.numeric(as.character(df$Response))),1),"%"),
             nrow(df), best_classifier, round(max(all_aucs),4),
             round(auc(rf_abl_roc),4),
             best_thresh, round(max(f1_scores,na.rm=TRUE),4),
             paste0("$",round(lasso_rmse,2)), round(lasso_r2,4),
             spp_r2,
             paste0(lift_df$lift[1],"x"),
             best_k, sum(df$Tier=="Premium"), sum(df$Tier=="Priority"),
             "AcceptedCmp5 (r = 0.328)", "Catalog (r = 0.221)")))
print(class_results)
