---
title: "Reproducible Research: Peer Assessment 1"
output: html_document
---

## Loading and preprocessing the data


```r
library(ggplot2)
activity <- read.csv("activity.csv", stringsAsFactors = FALSE)
activity$date <- as.Date(activity$date, format = "%Y-%m-%d")
str(activity)
```

```
## 'data.frame':	17568 obs. of  3 variables:
##  $ steps   : int  NA NA NA NA NA NA NA NA NA NA ...
##  $ date    : Date, format: "2012-10-01" "2012-10-01" ...
##  $ interval: int  0 5 10 15 20 25 30 35 40 45 ...
```

## What is mean total number of steps taken per day?


```r
daily <- aggregate(steps ~ date, data = activity, FUN = sum, na.rm = TRUE)
hist(daily$steps, breaks = 20, col = "steelblue",
     main = "Total steps per day (NAs ignored)", xlab = "Steps per day")
```

![plot of chunk daily_total](figure/daily_total-1.png)

```r
mean_steps   <- mean(daily$steps)
median_steps <- median(daily$steps)
```

The mean total steps per day is **10766.19** and the median is **10765**.

## What is the average daily activity pattern?


```r
pattern <- aggregate(steps ~ interval, data = activity, FUN = mean, na.rm = TRUE)
plot(pattern$interval, pattern$steps, type = "l", col = "darkgreen",
     xlab = "5-minute interval", ylab = "Average steps",
     main = "Average daily activity pattern")
```

![plot of chunk pattern](figure/pattern-1.png)

```r
max_interval <- pattern$interval[which.max(pattern$steps)]
```

The interval with the highest average number of steps is **835** (about 206.2 steps).

## Imputing missing values


```r
total_na <- sum(is.na(activity$steps))
total_na
```

```
## [1] 2304
```

There are **2304** rows with missing values.

Strategy: replace each missing value with the mean for that 5-minute interval across all days.


```r
imputed <- activity
idx <- which(is.na(imputed$steps))
imputed$steps[idx] <- pattern$steps[match(imputed$interval[idx], pattern$interval)]
sum(is.na(imputed$steps))
```

```
## [1] 0
```


```r
daily_imp <- aggregate(steps ~ date, data = imputed, FUN = sum)
hist(daily_imp$steps, breaks = 20, col = "tomato",
     main = "Total steps per day (after imputation)", xlab = "Steps per day")
```

![plot of chunk daily_imputed](figure/daily_imputed-1.png)

```r
mean_imp   <- mean(daily_imp$steps)
median_imp <- median(daily_imp$steps)
```

After imputation the mean is **10766.19** and the median is **10766.19**.
Before imputation they were 10766.19 and 10765.

The mean is essentially unchanged, because the imputed values equal the interval means. The median moves slightly toward the mean. Imputing adds whole days of average activity, so the total daily steps increase in the centre of the distribution, and the estimates of total daily steps are higher than when NAs were ignored.

## Are there differences in activity patterns between weekdays and weekends?


```r
imputed$daytype <- factor(
  ifelse(weekdays(imputed$date) %in% c("Saturday", "Sunday"), "weekend", "weekday"),
  levels = c("weekday", "weekend"))

pattern_wd <- aggregate(steps ~ interval + daytype, data = imputed, FUN = mean)

ggplot(pattern_wd, aes(interval, steps)) +
  geom_line(color = "blue") +
  facet_wrap(~ daytype, ncol = 1) +
  labs(x = "5-minute interval", y = "Average number of steps",
       title = "Weekday vs. weekend activity patterns")
```

![plot of chunk weekday](figure/weekday-1.png)

Weekday activity peaks sharply in the morning and is lower during the day, while weekend activity is spread more evenly across the day with a higher overall level.
