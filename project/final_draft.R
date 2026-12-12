#Background Info and Hypothesis

For my final project, I want to analyze data to see whether Maryland summers are warming at a faster rate than they were in the past. Climate change is an important topic, and I want to use data to see how it is affecting Maryland summers. I got the idea because I was sweating my ass off this summer.

My main hypothesis is that the average summer temperatures have increased since 1895 in Maryland. I want to further investigate whether the rate at which these temperatures are increasing has changed over time. The data I will be using for this analysis is from the National Oceanic and Atmospheric Administration (NOAA). I will analyze the data to search for potential upward trends.


#Data

The data from NOAA can be accessed here: https://www.ncei.noaa.gov/access/monitoring/climate-at-a-glance/statewide/time-series

For this project, I selected the state Maryland, a 3-month time period spanning from June to August, and a year range of 1895 to 2026 which is all the data the NOAA has. The data is aggregated statewide, not just individual weather stations. It is availible in CSV form below.

```{r}
library(tidyverse)
```
```{r}
climate_data <- read.csv("marylandsummers.csv", skip = 2)
```

```{r}
climate_data
```

The data set has two columns: date and the average temperature. For my project on evaluating whether climate change is accelerating, I only need these two. In my project, I will most likely group the date by the years of 1895-1950, 1951-200, 2001-2026, so that I can analyze the acceleration.

The data has 134 observations, which mean there is one average per summer, not per summer month. This still works for my project.

#Further research

I plan to compare the different time period and create a visualization of the average summer temperatures and how they might have changed since 1895. 

I could also potentially compare average nighttime and daytime temperatures to see whether one has increased faster than the other. I would need to download additional data from NOAA for this. I was trying to explore this option but was finding difficulty finding data on it. I don't know if looking at the maximum temperature for the daytime, and the minimum temperature for the nighttime would have the same result? I went ahead and downloaded those csv's below.

```{r}
daytime_high <- read.csv("summermax.csv", skip = 2)
```

```{r}
nighttime_low <- read.csv("summermin.csv", skip = 2)
```

Both also contain the same number of observations, meaning it marks the lowest and highest temperature for each summer. It also contains the two columns of date and temperature.

Going forward, the only question I have is if this is enough data for my analyses. Should I download the average, minimum, and maximum temperatures of each month instead? 
  
  #Changes after Feedback
  
  I will use the time periods 1895-1938, 1939-1982, and 1983-2026 because these are more equal in time. 

The daytime and nighttime averages will be labeled as "average daily lows" and "average daily highs".

My analysis will focus on rates of change, not just average differences.


#The Tests I could Run

The first thing I had to do before I ran any of my tests was properly name the column titles of my datasets. I discovered trying to run some of these that there was some extra heading. I tried to clean it up with "janitor" but then googled it and saw that I could just have R skip the first two rows so that the column headings were at the top. Now, both coloumns are clearly named Date and Value.

My starting point for this project would be to calculate the mean, median and standard deviation for each of the three time periods. These would give me baseline analysis of the general temperature trends and compare the different periods.


```{r}
climate_data <- climate_data |> 
  mutate(year = floor(Date / 100), time_period = case_when(
    year < 1938 ~ "early",
    year < 1982 ~ "middle",
    year < 2026 ~ "late"))

daytime_high <- daytime_high |>
  mutate( year = floor(Date / 100), time_period = case_when(
    year < 1938 ~ "early",
    year < 1982 ~ "middle",
    year < 2026 ~ "late"))

nighttime_low <- nighttime_low |>
  mutate(year = floor(Date / 100), time_period = case_when(
    year < 1938 ~ "early",
    year < 1982 ~ "middle",
    year < 2026 ~ "late"))
```

I had to add the "year = floor(date / 100)," because the average temperatures for the summer are recorded as "193808" because they were recorded in August each year. So I googled and used the floor to round down the year after it divides by 100, to get rid of the 08.

Now that they are grouped, I can start with the calculations.

```{r}
climate_data |>
  group_by(time_period) |>
  summarize(mean_temp = mean(Value, na.rm = TRUE), median_temp = median(Value, na.rm = TRUE), sd_temp = sd(Value, na.rm = TRUE))
```
```{r}
daytime_high |>
  group_by(time_period) |>
  summarize(mean_temp = mean(Value, na.rm = TRUE), median_temp = median(Value, na.rm = TRUE), sd_temp = sd(Value, na.rm = TRUE))

nighttime_low |>
  group_by(time_period) |>
  summarize(mean_temp = mean(Value, na.rm = TRUE), median_temp = median(Value, na.rm = TRUE), sd_temp = sd(Value, na.rm = TRUE))
```

Next, rate of change.

One of the most important parts of my project would be to calculate rates of change in temperature. I think regression will be another useful part of this analysis. I could create a scatter plot of the average summer temperatures per year, and add a regression line to show the relationship between the two. I could also break down each time period into a different scatterplot, to show the difference in slopes, which helps with my analysis on whether Maryland summers are warming faster than they were in the past.

I'll start with the climate data, and do a scatterplot of all of it first.

```{r}
climate_data |> 
  ggplot() +
  geom_point(aes(x = year, y = Value)) +
  geom_smooth(aes(x = year, y = Value), method = "lm")
```

The graph seems to show that there is a positive linear relationship between the year and temperature.

Next I will separate it by time period to see if the relationship changes over time.

```{r}
climate_data |>
  filter(time_period == "early") |>
  ggplot() +
  geom_point(aes(x = year, y = Value)) +
  geom_smooth(aes(x = year, y = Value), method = "lm")

climate_data |>
  filter(time_period == "middle") |>
  ggplot() +
  geom_point(aes(x = year, y = Value)) +
  geom_smooth(aes(x = year, y = Value), method = "lm")

climate_data |>
  filter(time_period == "late") |>
  ggplot() +
  geom_point(aes(x = year, y = Value)) +
  geom_smooth(aes(x = year, y = Value), method = "lm")
```


Another part of my analysis is comparing the average daily highs and average daily lows. I will use the same regression approach to compare their rates of change.

```{r}
daytime_high |>
  filter(time_period == "early") |>
  ggplot() +
  geom_point(aes(x = year, y = Value)) +
  geom_smooth(aes(x = year, y = Value), method = "lm")

daytime_high |>
  filter(time_period == "middle") |>
  ggplot() +
  geom_point(aes(x = year, y = Value)) +
  geom_smooth(aes(x = year, y = Value), method = "lm")

daytime_high |>
  filter(time_period == "late") |>
  ggplot() +
  geom_point(aes(x = year, y = Value)) +
  geom_smooth(aes(x = year, y = Value), method = "lm")
```

And daily average lows:

```{r}
nighttime_low |>
  filter(time_period == "early") |>
  ggplot() +
  geom_point(aes(x = year, y = Value)) +
  geom_smooth(aes(x = year, y = Value), method = "lm")

nighttime_low |>
  filter(time_period == "middle") |>
  ggplot() +
  geom_point(aes(x = year, y = Value)) +
  geom_smooth(aes(x = year, y = Value), method = "lm")

nighttime_low |>
  filter(time_period == "late") |>
  ggplot() +
  geom_point(aes(x = year, y = Value)) +
  geom_smooth(aes(x = year, y = Value), method = "lm")
```

Altogether, I can compare these regression lines to see whether the warming has accelerated.


Finally, I could use statistical significance testing to see whether the change in temperature is statistically significant. I will compare the slopes and see if the rate of warming has changes, and will use p-values to determine whether it is a statistically significant change.

```{r}
t.test(
  Value ~ time_period,
  data = climate_data |>
    filter(time_period %in% c("early", "middle")))
```

```{r}
t.test(
  Value ~ time_period,
  data = climate_data |>
    filter(time_period %in% c("middle", "late")))
```
```{r}
t.test(
  Value ~ time_period,
  data = climate_data |>
    filter(time_period %in% c("early", "late")))
```
While the first value doesn't suggest any significance, the second two do. These suggest that Maryland summer temperatures have increased more in the most recent period.


#Trial and Errors

As per my feedback on the last portion of this project, I need to evaluate whether the average temperatures are increasing faster, not just comparing the average temperatures across the different periods. 

To do this, I first need to fix my boundaries:
  
  ```{r}
climate_periods <- climate_data |>
  mutate(year = as.integer(Date %/% 100)) |>
  filter(
    between(year, 1895, 2026),
    !is.na(Value)
  ) |>
  mutate(
    period = case_when(
      year <= 1938 ~ "Early",
      year <= 1982 ~ "Middle",
      TRUE ~ "Late"
    ),
    period = factor(period, levels = c("Early", "Middle", "Late")),
    year_centered = year - 1895
  )
```

This code was provided by Professor Willis. He also provided code to verify: 
  
  ```{r}
# Check the boundaries and number of summers.
climate_periods |>
  group_by(period) |>
  summarize(
    first_year = min(year),
    last_year = max(year),
    summers = n(),
    .groups = "drop"
  )
```
Which confirms that my data has been separated correctly.

Since that all worked, and there were no errors, I will instead explain my understanding of what this code did to show the lesson I learned. 

My original code separated the data into three time periods using the case_when() function. The time periods that I had were 1895-1938, 1939-1982, and 1983-2026.  In my professor's code, it created a whole new table with the proper dates, eliminated any missed entries, and will allow me to use a separate dataset for my new regression analysis. He also set a time element to the data via the factor() function. This sets Early, Middle, and Late time periods into chronological order. The regression model will make Early the "reference" period, meaning the other two will be compared to it.

I looked up the description of the factor() function here: https://www.datacamp.com/tutorial/factors-in-r

Next, I will use the code provided for the regression model.

```{r}
climate_periods <- climate_periods |>
  mutate(
    decade = (year - 1895) / 10,
    period = factor(period, levels = c("Early", "Middle", "Late"))
  )

model <- lm(Value ~ decade * period, data = climate_periods)
```

It ran with no errors.

```{r}
summary(model)
```

This shows that there is not statistical evidence that Maryland's summer warming rate has accelerated compared to the Early period.

Now, let's calculate the warming rates.

The summary above fives us the warming rate for Early, and then the difference for each period. So, to get the warming rate for each period, I'm assuming I have to just add them together like so:

  My feedback then tells me to calculate the uncertainty of these numbers. To do this I will calculate Confidence Intervals. Using code from the HW9_CarTheft_CI.Rmd, I will run this code to calculate standard error and margin of error: 
  
  ```{r}
early_se <- 0.1406
```

```{r}
early_margin_error <- qt(0.975, df = 126) * early_se
```

```{r}
early_ci_lower <- early_rate - early_margin_error
early_ci_upper <- early_rate + early_margin_error
```

And then I want it displayed here: 
  ```{r}
early_ci_lower
early_ci_upper
```
And then the same for the other periods: 
  
  ```{r}
middle_se <- 0.1989
```

```{r}
middle_margin_error <- qt(0.975, df = 126) * middle_se
```

```{r}
middle_ci_lower <- middle_rate - middle_margin_error
middle_ci_upper <- middle_rate + middle_margin_error
```

And then I want it displayed here: 
  ```{r}
middle_ci_lower
middle_ci_upper
```
```{r}
late_se <- 0.1989
```

```{r}
late_margin_error <- qt(0.975, df = 126) * late_se
```

```{r}
late_ci_lower <- late_rate - late_margin_error
late_ci_upper <- late_rate + late_margin_error
```

And then I want it displayed here: 
  ```{r}
late_ci_lower
late_ci_upper
```

***I want to note that this is all using the numbers provided in the "decade:periodMiddle" and "decade:periodLate" rather than the "periodMiddle" and "periodLate" which I am pretty sure are the ones that show me the actual rates because of the way the code was set up.

In the early and middle periods, the lower CI is negative, while the upper is positive, meaning there isn't enough statistical evidence to suggest a trend. But in the late period, both CI bounds are positive, which means  that there is statistical evidence that there is a warming trend.

However, because the p-values are above .05 (middle vs. early is .0929 and late vs. early is .1217), this means that my current results show that recent summers are warming but there isn't enough statistical significance that the warming rate itself has accelerated.

Now, let me run the same tests on my daytime and nighttime temperatures.

```{r}
daytime_periods <- daytime_high |>
  mutate(year = as.integer(Date %/% 100)) |>
  filter(
    between(year, 1895, 2026),
    !is.na(Value)
  ) |>
  mutate(
    period = case_when(
      year <= 1938 ~ "Early",
      year <= 1982 ~ "Middle",
      TRUE ~ "Late"
    ),
    period = factor(period, levels = c("Early", "Middle", "Late")),
    year_centered = year - 1895
  )


nighttime_periods <- nighttime_low |>
  mutate(year = as.integer(Date %/% 100)) |>
  filter(
    between(year, 1895, 2026),
    !is.na(Value)
  ) |>
  mutate(
    period = case_when(
      year <= 1938 ~ "Early",
      year <= 1982 ~ "Middle",
      TRUE ~ "Late"
    ),
    period = factor(period, levels = c("Early", "Middle", "Late")),
    year_centered = year - 1895
  )
```

```{r}
daytime_periods <- daytime_periods |>
  mutate(
    decade = (year - 1895) / 10,
    period = factor(period, levels = c("Early", "Middle", "Late"))
  )

daymodel <- lm(Value ~ decade * period, data = daytime_periods)
```

```{r}
nighttime_periods <- nighttime_periods |>
  mutate(
    decade = (year - 1895) / 10,
    period = factor(period, levels = c("Early", "Middle", "Late"))
  )

nightmodel <- lm(Value ~ decade * period, data = nighttime_periods)
```

```{r}
summary(daymodel)
```
```{r}
dayearly_rate <- 0.32333
daymiddle_rate <- 0.32333 - 0.60261
daylate_rate <- 0.32333 - 0.02544
```

```{r}
dayearly_se <- 0.17620
daymiddle_se <- 0.24918
daylate_se <- 0.24918
```

```{r}
dayearly_margin_error <- qt(0.975, df = 126) * dayearly_se
daymiddle_margin_error <- qt(0.975, df = 126) * daymiddle_se
daylate_margin_error <- qt(0.975, df = 126) * daylate_se
```

```{r}
dayearly_ci_lower <- dayearly_rate - dayearly_margin_error
dayearly_ci_upper <- dayearly_rate + dayearly_margin_error

daymiddle_ci_lower <- daymiddle_rate - daymiddle_margin_error
daymiddle_ci_upper <- daymiddle_rate + daymiddle_margin_error

daylate_ci_lower <- daylate_rate - daylate_margin_error
daylate_ci_upper <- daylate_rate + daylate_margin_error
```

And then I want it displayed here: 
  ```{r}
dayearly_ci_lower
dayearly_ci_upper

daymiddle_ci_lower
daymiddle_ci_upper

daylate_ci_lower
daylate_ci_upper
```
None of these show sufficient statistical evidence that daytime highs had a warming trend based on their confidence intervals and standard error. However, the middle period vs the early period has a p-value of 0.0170, which is less than .05, which means that there was statistical significance. The warming rate was -0.60261, which means it was significantly lower during this period.

```{r}
summary(nightmodel)
```
```{r}
nightearly_rate <- -0.007822
nightmiddle_rate <- -0.007822 - 0.075335
nightlate_rate <- -0.007822 + 0.633968
```

```{r}
nightearly_se <- 0.134960
nightmiddle_se <- 0.190862
nightlate_se <- 0.190862
```

```{r}
nightearly_margin_error <- qt(0.975, df = 126) * nightearly_se
nightmiddle_margin_error <- qt(0.975, df = 126) * nightmiddle_se
nightlate_margin_error <- qt(0.975, df = 126) * nightlate_se
```

```{r}
nightearly_ci_lower <- nightearly_rate - nightearly_margin_error
nightearly_ci_upper <- nightearly_rate + nightearly_margin_error

nightmiddle_ci_lower <- nightmiddle_rate - nightmiddle_margin_error
nightmiddle_ci_upper <- nightmiddle_rate + nightmiddle_margin_error

nightlate_ci_lower <- nightlate_rate - nightlate_margin_error
nightlate_ci_upper <- nightlate_rate + nightlate_margin_error
```

And then I want it displayed here: 
  ```{r}
nightearly_ci_lower
nightearly_ci_upper

nightmiddle_ci_lower
nightmiddle_ci_upper

nightlate_ci_lower
nightlate_ci_upper
```

This is a different result than the daytime highs because the late period has two positive bounds, which means that there is a statistically significant warming trend.

This could suggest that nighttime temperatures have been increasing even as daytime temps do not.

The late period has a p-value of 0.00117, which means there was a statistically significant faster period of warming because the rate of warming during this period was 0.633968.


Overall, with these three models, I now know that Maryland's summer temperatures don't follow the same pattern in daytime and nighttime temperatures. The statistical significance changed in each model.

For overall summer temperatures, the warming rate increased from 0.1551 in the Early period to 0.4650 in the Late period. However, because the p-value was not statistically significant. Therefore, I can't conclude yet that the summer temperatures have a significantly accelerated warming rate pattern. 

My daytime highs told a bit of a different story. The warming rate decreased from 0.3233 in the Early period to -0.2793 in the Middle period, which was a statistically significant change (the p-value was 0.0170). This is interesting to me as, during the Late period, the warming rate rose to 0.2979, but it was not statistically significant change from the Early period.

And finally, the nighttime low temperatures showed no statistical significant change in warming rates between the Early and Middle periods. However, during the Late period, the warming rate increased to 0.6261 from -0.007822 in the Early period. This had a p-value of 0.9188, which means it was statistically significant.

My analysis here does give me some answers for my research question. While they suggest that the nighttime temperatures are warming at a faster rate, I cannot state that Maryland's average summer temperatures as a whole are warming faster than they were in the past.

Going forward I need to ask a few questions:
  - Why are nighttime temperatures increasing in warming rate the way they are, but not daytime? What other factors is my analysis missing?
  - Would using different time periods give me different results? Would breaking the Late period into more groups show even further acceleration?