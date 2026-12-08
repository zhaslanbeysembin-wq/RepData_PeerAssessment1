---
title: "Reproducible Research: Activity Monitoring Analysis"
output: html_document
---

## Loading and preprocessing the data


``` r
knitr::opts_chunk$set(echo = TRUE, fig.path = "figure/", dev = "png",
                      fig.width = 8, fig.height = 5)
activity <- read.csv(unz("activity.zip", "activity.csv"),
                     na.strings = "NA")
activity$date <- as.Date(activity$date)
stopifnot(nrow(activity) == 17568)
head(activity)
```

```
##   steps       date interval
## 1    NA 2012-10-01        0
## 2    NA 2012-10-01        5
## 3    NA 2012-10-01       10
## 4    NA 2012-10-01       15
## 5    NA 2012-10-01       20
## 6    NA 2012-10-01       25
```

## What is mean total number of steps taken per day?

Exclude missing measurements and days with no observations.


``` r
daily <- aggregate(steps ~ date, data = activity, FUN = sum)
breaks <- seq(0, 25000, by = 2500)
hist(daily$steps, breaks = breaks, col = "steelblue",
     main = "Daily steps (observed data)", xlab = "Total daily steps")
```

![plot of chunk daily](figure/daily-1.png)

``` r
mean(daily$steps)
```

```
## [1] 10766.19
```

``` r
median(daily$steps)
```

```
## [1] 10765
```

The observed mean is 1.076619 &times; 10<sup>4</sup> steps per day;
the median is 10765 steps.

## What is the average daily activity pattern?


``` r
interval_mean <- aggregate(steps ~ interval, data = activity, FUN = mean)
plot(interval_mean$interval, interval_mean$steps, type = "l",
     xlab = "Five-minute interval (HHMM)", ylab = "Mean steps",
     main = "Average daily activity", col = "steelblue")
```

![plot of chunk interval](figure/interval-1.png)

``` r
interval_mean[which.max(interval_mean$steps), ]
```

```
##     interval    steps
## 104      835 206.1698
```

The most active interval is 0835
(HHMM).

## Imputing missing values


``` r
missing <- is.na(activity$steps)
sum(missing)
```

```
## [1] 2304
```

``` r
filled <- activity
filled$steps[missing] <- interval_mean$steps[
  match(filled$interval[missing], interval_mean$interval)]
stopifnot(!anyNA(filled$steps))
daily_filled <- aggregate(steps ~ date, data = filled, FUN = sum)
hist(daily_filled$steps, breaks = breaks, col = "steelblue",
     main = "Daily steps after imputation", xlab = "Total daily steps")
```

![plot of chunk imputation](figure/imputation-1.png)

``` r
mean(daily_filled$steps)
```

```
## [1] 10766.19
```

``` r
median(daily_filled$steps)
```

```
## [1] 10766.19
```

There are 2304 missing measurements. Replace each missing
value with the mean for its corresponding five-minute interval, calculated
from available observations. All original nonmissing measurements are retained.
After imputation, the mean is 1.076619 &times; 10<sup>4</sup> and
the median is 1.076619 &times; 10<sup>4</sup> steps per day.
The mean is essentially unchanged while the median shifts slightly toward the mean.
Imputing interval means adds days with typical activity and can reduce
estimated variability; the imputed measurements are not new observations.

## Are there differences in activity patterns between weekdays and weekends?


``` r
filled$daytype <- factor(ifelse(as.POSIXlt(filled$date)$wday %in% c(0, 6),
                                "weekend", "weekday"),
                          levels = c("weekday", "weekend"))
by_type <- aggregate(steps ~ interval + daytype, data = filled, FUN = mean)
op <- par(mfrow = c(2, 1), mar = c(4, 4, 2, 1))
for (kind in c("weekend", "weekday")) {
  d <- subset(by_type, daytype == kind)
  plot(d$interval, d$steps, type = "l", ylim = c(0, max(by_type$steps)),
       main = kind, xlab = "Five-minute interval (HHMM)",
       ylab = "Mean steps", col = "steelblue")
}
```

![plot of chunk daytype](figure/daytype-1.png)

``` r
par(op)
```

Weekdays show a pronounced morning peak; weekend activity is more spread
throughout the day. This is a descriptive comparison of one participant,
not a population-level inference.
