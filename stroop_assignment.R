# R course
# Week 6
# Maya Badash
# 206379414

# Part A

library(dplyr)
files <- list.files("stroop_data", full.names = TRUE)
files <- files[grepl("[.]csv$", files)]
df <- data.frame()

for (file in files) {
  df <- rbind(df, read.csv(file))
}

length(unique(df$subject))
length(unique(df$condition))

sum(is.na(df$rt))
mean(is.na(df$rt)) * 100

hist(df$rt[df$condition == "congruent"])
hist(df$rt[df$condition == "incongruent"])

# Part B

find_outliers <- function(rt) {
  m <- mean(rt, na.rm = TRUE)
  s <- sd(rt, na.rm = TRUE)
  outliers <- ifelse(rt > m + 2 * s, TRUE, FALSE)
  return(outliers)
}

subjects <- unique(df$subject)
all_outliers <- c()

for (i in subjects) {
  subject_rt <- df$rt[df$subject == i]
  subject_outliers <- find_outliers(subject_rt)
  all_outliers <- c(all_outliers, subject_outliers)
}

df <- mutate(df, outlier = all_outliers)


# Part C
for (i in subjects) {
  print(c(i, sum(df$outlier[df$subject == i], na.rm = TRUE)))
}

df_clean <- df[df$outlier == FALSE, ]
hist(df_clean$rt[df_clean$condition == "congruent"])
hist(df_clean$rt[df_clean$condition == "incongruent"])
