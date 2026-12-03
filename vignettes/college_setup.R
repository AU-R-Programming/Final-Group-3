library(ISLR2)
college_df <- College

college_df$Outstate <- NULL
college_df$Private <- ifelse(college_df$Private == "yes", 1, 0)

set.seed(2026)
train_idx <- sample(seq_len(nrow(college_df)), size = floor(0.7 * nrow(college_df)))

train_df <- college_df[train_idx, ]
test_df <- college_df[-train_idx, ]

