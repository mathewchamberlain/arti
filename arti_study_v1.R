## load libraries
library(randomForest)
library(ggplot2)
library(readxl)

## load data
A <- read_excel("ARTI Admission_Side Project Data.xlsx")

## remove n/a
A = A[A$`FINAL - admissionunrelated/related` != 'n/a',]
A = A[!is.na(A$`FINAL - admissionunrelated/related`),]

## check for NA values
kmu = apply(A, 2, function(x) {sum(is.na(x))})
A = A[, kmu == 0]

## remove columns
A = A[,! colnames(A) %in% c("Index Visit Diagnosis per A/P" ,'service_dt', "Note from Index Visit with PHI removed", "Reason for visit per HPI (free text, make codes later)", "Prescriptions (free text; code later)", "Discharge summary")]

## clean data
A$target = factor(A$`FINAL - admissionunrelated/related`)

## remove other classifications
A = A[,-c(1,2,3)]

## clean column names
xx <- c("PHFU", "ID", "Sex", "Obs", "Inp", "age", "gender", 'ethnicity',
                 'telemed', 'refclinic', 'respswab', 'CXR', 'daysafterARTI', 'staylength',
                 'lungdisease', 'diabetes', 'immsupp', 'givenIVlasix', 'givenIVabx', 'target')
dd = data.frame(old = colnames(A), new = xx)
colnames(A) <- xx
A = A[,colnames(A) != 'givenIVabx']
A = A[,!colnames(A) %in% c("givenIVlasix", "ID", "Obs", "telemed")]
A = A[A$daysafterARTI < 15,]
A$COPD = 1 * (grepl(pattern = "COPD", x = A$lungdisease))
A$asthma = 1 * (grepl(pattern = "asthma", x = A$lungdisease))
A$lungdisease_other = 1 * (grepl(pattern = "1 ", x = A$lungdisease) & A$asthma == 0 & A$COPD == 0)
A = A[,colnames(A) != 'lungdisease']
A$agebinned = 1 * (A$age < 65)
A$COPD_age = A$agebinned + A$COPD
A$COPD_age = factor(A$COPD_age)
A$asthma_age = A$agebinned + A$asthma
A$asthma_age = factor(A$asthma_age)

## build model
rf = randomForest(target ~ ., data = A, importance = TRUE)

# Importance matrix:
# - For regression: %IncMSE and IncNodePurity
# - For classification: MeanDecreaseAccuracy and MeanDecreaseGini
library(dplyr)
imp <- importance(rf)
imp_df <- as.data.frame(imp) |>
  tibble::rownames_to_column("feature") |>
  mutate(score = MeanDecreaseAccuracy) |>
  arrange(desc(score)) |>
  slice(1:20)
ggplot(imp_df, aes(x = reorder(feature, score), y = score)) +
  geom_col(fill = "#1B9E77") +
  coord_flip() +
  labs(title = "Top 20 variable importances (randomForest)",
       x = "Feature", y = "Importance (permutation / accuracy)") +
  theme_minimal(base_size = 13)

## make boxplot
library(Seurat)
library(ggpubr)
A$COPD[A$COPD == 0] = 'COPD-'
A$COPD[A$COPD == 1] = 'COPD+'
ggplot(A, aes(x=target, y=daysafterARTI, fill=target)) +
  geom_boxplot() + xlab("ARTI related?") + ylab("Post-ARTI hospitilization time (days)") + theme_bw() + RotatedAxis() + geom_jitter() + stat_compare_means()+ ggtitle("Time to hospitilization") + facet_wrap(~COPD) + NoLegend()
ggplot(A, aes(x=target, y=daysafterARTI, fill=target)) +
  geom_boxplot() + xlab("ARTI related?") + ylab("Post-ARTI hospitilization time (days)") + theme_bw() + RotatedAxis() + geom_jitter() + stat_compare_means()+ ggtitle("Time to hospitilization") + facet_wrap(~asthma) + NoLegend()

## get statistical significance for COPD
chisq.test(table(A$COPD, A$target))
chisq.test(table(A$respswab, A$target))

## save data
write.csv(x = A, file = 'processed_data_127charts_v1.csv', quote = F, row.names = F)
