# Reproducible Research: Peer Assessment 1


## Loading and preprocessing the data

```r
library(data.table)
activity <- fread("activity.csv")
```


## What is mean total number of steps taken per day?
#### Histogram of the total number of steps taken each day

```r
library(plyr)
sumByDate <- aggregate(activity$steps, by = list(activity$date), FUN = sum)
hist(sumByDate$x, main = "Total Steps by Day", xlab = "Steps")
```

![plot of chunk unnamed-chunk-2](figure/unnamed-chunk-2.png) 

#### Mean and Median Steps per day
<b>Mean steps per day:</b>

```r
mean(sumByDate$x, na.rm = T)
```

```
## [1] 10766
```

<b>Median steps per day:</b>

```r
median(sumByDate$x, na.rm = T)
```

```
## [1] 10765
```


## What is the average daily activity pattern?
#### Time series of average number of steps taken versus the 5-minute interval


```r
avgByInterval <- aggregate(activity$steps, by = list(activity$interval), FUN = mean, 
    na.rm = T)
plot(avgByInterval, typ = "l", main = "Steps by 5 min Interval", ylab = "Steps", 
    xlab = "Interval")
```

![plot of chunk unnamed-chunk-5](figure/unnamed-chunk-5.png) 

#### Inteval with the maxiumum average value is the 08:35 interval, as shown by the code below:

```r
avgByInterval$Group.1[which.max(avgByInterval[, 2])]
```

```
## [1] 835
```


## Imputing missing values
#### Method for substituting NAs:
The method I used for substituting NAs was to take the averarges for each interval and then substitute those for each NA. 

```r
library(zoo)
activity$stepNoNA <- na.aggregate(activity$steps, by = list(activity$interval), 
    FUN = mean, na.rm = T)
noNaActivity <- activity
noNaActivity$steps <- na.aggregate(activity$steps, by = list(activity$interval), 
    FUN = mean, na.rm = T)
noNaSumByDate <- aggregate(noNaActivity$steps, by = list(noNaActivity$date), 
    FUN = sum)
```

#### Histogram of the total number of steps taken each day after missing values were imputed

```r
par(mfrow = c(1, 2))
hist(sumByDate$x, main = "Tot. Steps by Day (original)", xlab = "Steps")
hist(noNaSumByDate$x, main = "Tot. Steps by Day (NAs replaced)", xlab = "Steps")
```

![plot of chunk unnamed-chunk-8](figure/unnamed-chunk-8.png) 

<b>Mean steps per day are the same after substituting NAs:</b>

```r
mean(noNaSumByDate$x)
```

```
## [1] 10766
```

<b>Mean steps per day are 1 more (vs.10765) after substituting NAs:</b>

```r
median(noNaSumByDate$x)
```

```
## [1] 10766
```


## Are there differences in activity patterns between weekdays and weekends?
#### Panel plot comparing the average number of steps taken per 5-minute interval across weekdays and weekends

```r
library(lattice)
activity$day <- weekdays(as.Date(activity$date))
activity$wend <- as.factor(ifelse(activity$day %in% c("Saturday", "Sunday"), 
    "Weekend", "Weekday"))
xyplot(stepNoNA ~ interval | factor(wend), data = activity, type = "l", layout = (c(1, 
    2)), main = "Weekday vs Weekend Steps", xlab = "Interval", ylab = "Steps")
```

![plot of chunk unnamed-chunk-11](figure/unnamed-chunk-11.png) 

