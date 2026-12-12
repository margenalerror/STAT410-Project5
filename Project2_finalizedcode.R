library(dplyr)
set.seed(123)
url <- "https://catalogue.data.gov.bc.ca/dataset/e43be180-7511-4e6f-84d3-ad6c9f5c3e2b/resource/09a4eba7-c357-4764-8ef8-5f0499e11a3e/download/bc_liquor_store_product_price_list_june_2025.csv"
data <- read.csv(url)
plot(
  x = 1:nrow(data),
  y = data$PRODUCT_ALCOHOL_PERCENT,
  main = "Product Alcohol Percentage vs. Index Position",
  xlab = "Index Position",
  ylab = "Product Alcohol Percentage",
  pch = 16
)

acf_result <- acf(
  data$PRODUCT_ALCOHOL_PERCENT,
  lag.max = 60,
  main = "Autocorrelation of Product Alcohol Percentage"
)

population_size <- nrow(data)

#Choose sample size 
z <- 1.96       #Z-Score
E <- 1          #Margin of error
S <- sd(data$PRODUCT_ALCOHOL_PERCENT)   #Standard deviation of alcohol percentage

sample_size <- ceiling(
  (population_size * z^2 * S^2) /
    ((population_size - 1) * E^2 + z^2 * S^2)
)
k <- floor(population_size / sample_size)   #Sampling interval

# Population summary and sample-size planning
print(c(Population_size = population_size,
        Missing = sum(is.na(data$PRODUCT_ALCOHOL_PERCENT)),
        Zeros = sum(data$PRODUCT_ALCOHOL_PERCENT == 0, na.rm = TRUE),
        Population_mean = mean(data$PRODUCT_ALCOHOL_PERCENT),
        SD = S, Sample_size = sample_size, Interval = k))

# Autocorrelation values at multiples of the sampling interval
lags <- seq(k, 60, by = k)
acf_values <- as.numeric(acf_result$acf[lags + 1])
points(lags, acf_values, col = "red", pch = 19)
print(data.frame(Lag = lags, ACF = round(acf_values, 3)))

#Mean of one systematic sample
r <- sample.int(population_size, size = 1)
indices <- ((r - 1 + (0:(sample_size - 1)) * k) %% population_size) + 1
systematic_sample <- data$PRODUCT_ALCOHOL_PERCENT[indices]
print(c(Start = r, Sample_mean = mean(systematic_sample),
        Sample_size = length(systematic_sample)))

#Means of all N possible circular systematic samples
sample_means <- numeric(population_size)
population_mean <- mean(data$PRODUCT_ALCOHOL_PERCENT)
for (r2 in 1:population_size) {
  indices <- ((r2 - 1 + (0:(sample_size - 1)) * k) %% population_size) + 1
  sample_means[r2] <- mean(
    data$PRODUCT_ALCOHOL_PERCENT[indices]
  )
}
hist(
  sample_means,
  main = "Distribution of Possible Systematic Sample Means",
  xlab = "Mean Alcohol Percentage (%)", col = "skyblue", breaks = 24,
  ylab = "Number of starting rows"
)
abline(v = population_mean, col = "red", lwd = 2)
abline(v = mean(systematic_sample), col = "black", lty = 2, lwd = 2)
legend("topleft", legend = c("Population mean", "Selected sample mean"),
       col = c("red", "black"), lty = c(1, 2), lwd = 2, bty = "n")
print(c(Mean_of_all_sample_means = mean(sample_means),
        Population_mean = population_mean))
var_sys_mean <- mean((sample_means-population_mean)^2) #Variance of systematic sampling means
sd_sys_mean <- sqrt(var_sys_mean)

#Stratified sampling
wine <- filter(data, ITEM_CATEGORY_NAME== "Wine")
spirits <- filter(data,ITEM_CATEGORY_NAME== "Spirits")
beer <- filter(data,ITEM_CATEGORY_NAME== "Beer")
refreshment_beverages <- filter(data,ITEM_CATEGORY_NAME== "Refreshment Beverages")
general_merchandise <- filter(data,ITEM_CATEGORY_NAME== "General Merchandise")

size_1 <- floor(sample_size*(nrow(wine)/population_size))
size_2 <- floor(sample_size*(nrow(spirits)/population_size))
size_3 <- floor(sample_size*(nrow(beer)/population_size))
size_4 <- ceiling(sample_size*(nrow(refreshment_beverages)/population_size))
size_5 <- ceiling(sample_size*(nrow(general_merchandise)/population_size))
sample_size_strat <- sum(size_1, size_2, size_3, size_4, size_5)
s_1 <- sample(wine$PRODUCT_ALCOHOL_PERCENT, size_1)
s_2 <- sample(spirits$PRODUCT_ALCOHOL_PERCENT, size_2)
s_3 <- sample(beer$PRODUCT_ALCOHOL_PERCENT, size_3)
s_4 <- sample(refreshment_beverages$PRODUCT_ALCOHOL_PERCENT, size_4)
s_5 <- sample(general_merchandise$PRODUCT_ALCOHOL_PERCENT, size_5)
var_s_1 <- var(s_1)         #Variance of stratum 1
var_s_2 <- var(s_2)         #Variance of stratum 2
var_s_3 <- var(s_3)         #Variance of stratum 3
var_s_4 <- var(s_4)         #Variance of stratum 4
var_s_5 <- var(s_5)         #Variance of stratum 5
stratified_sample <- c(s_1, s_2, s_3, s_4, s_5)

stratified_sample_mean <- (nrow(wine)/population_size)*mean(s_1)+
  (nrow(spirits)/population_size)*mean(s_2)+
  (nrow(beer)/population_size)*mean(s_3)+
  (nrow(refreshment_beverages)/population_size)*mean(s_4)+
  (nrow(general_merchandise)/population_size)*mean(s_5)

f1 <- length(s_1)/nrow(wine)
f2 <- length(s_2)/nrow(spirits)
f3 <- length(s_3)/nrow(beer)
f4 <- length(s_4)/nrow(refreshment_beverages)
f5 <- length(s_5)/nrow(general_merchandise)
var_strat_mean <- (nrow(wine)/population_size)^2*(1-f1)*(var(s_1)/length(s_1))+
  (nrow(spirits)/population_size)^2*(1-f2)*(var(s_2)/length(s_2))+
  (nrow(beer)/population_size)^2*(1-f3)*(var(s_3)/length(s_3))+
  (nrow(refreshment_beverages)/population_size)^2*(1-f4)*(var(s_4)/length(s_4))+
  (nrow(general_merchandise)/population_size)^2*(1-f5)*(var(s_5)/length(s_5))

sd_strat_mean <- sqrt(var_strat_mean)
# Table 1: population statistics and sample allocation
strata <- list(wine, spirits, beer,
               refreshment_beverages, general_merchandise)
category_names <- c("Wine", "Spirits", "Beer",
                    "Refreshment Beverages", "General Merchandise")
Nh <- sapply(strata, nrow)
nh <- c(size_1, size_2, size_3, size_4, size_5)
stratum_means <- sapply(strata, function(x) mean(x$PRODUCT_ALCOHOL_PERCENT))
stratum_sd <- sapply(strata, function(x) sd(x$PRODUCT_ALCOHOL_PERCENT))

table1 <- data.frame(Category = category_names,
                     Population = Nh, Sample = nh,
                     Mean = round(stratum_means, 2),
                     SD = round(stratum_sd, 2))
print(rbind(table1,
            data.frame(Category = "Total", Population = population_size,
                       Sample = sample_size_strat, Mean = round(population_mean, 2),
                       SD = round(S, 2))), row.names = FALSE)

# Simple Random Sampling
srs_sample <- sample(
  data$PRODUCT_ALCOHOL_PERCENT,
  size = sample_size,
  replace = FALSE
)
srs_sample_mean <- mean(srs_sample)
srs_sample_var <- var(srs_sample)

# Design-based variance of SRS sample mean
var_srs_mean <- (1 - sample_size/population_size) *
  srs_sample_var / sample_size

sd_srs_mean <- sqrt(var_srs_mean) # SRS standard error


table2 <- data.frame(Model = c("Systematic Sampling", "Stratified Sampling",
           "Simple Random Sampling"), 
           Sample_Size = c(sample_size,sample_size_strat,length(srs_sample)),
           Sample_Mean = c(mean(systematic_sample),stratified_sample_mean,srs_sample_mean),
           Variance = c(var_sys_mean,var_strat_mean,var_srs_mean),
           Standard_Error = c(sd_sys_mean,sd_strat_mean,sd_srs_mean)
           )
print(table2, row.names = FALSE)

# Exact variance comparison for the alcohol percentage outcome
# Use the full-population stratum variances, rather than sample variances.
exact_strat_var <- sum((Nh / population_size)^2 *
                         (1 - nh / Nh) * stratum_sd^2 / nh)
exact_srs_var <- (1 - sample_size / population_size) * S^2 / sample_size

exact_alcohol_var <- c(var_sys_mean, exact_strat_var, exact_srs_var)
print(data.frame(Design = table2$Model, Sample_Size = sample_size,
                 Exact_Variance = exact_alcohol_var,
                 Exact_SE = sqrt(exact_alcohol_var)), row.names = FALSE)

print(c(Stratified_variance_reduction_vs_systematic =
          100 * (1 - var_strat_mean / var_sys_mean),
        Stratified_variance_reduction_vs_SRS =
          100 * (1 - var_strat_mean / var_srs_mean)))

# Table 3: preliminary product price analysis using exact design variances
price <- data$PRODUCT_PRICE
price_sd <- sd(price)
price_n <- ceiling(population_size * z^2 * price_sd^2 /
                     ((population_size - 1) * 200^2 + z^2 * price_sd^2))
price_k <- floor(population_size / price_n)
print(c(Min_price = min(price), Max_price = max(price),
        Mean_price = mean(price), SD_price = price_sd,
        Sample_size = price_n, Interval = price_k))

# Allocate the price sample proportionally using largest remainders.
price_quotas <- price_n * Nh / population_size
price_nh <- floor(price_quotas)
remaining <- price_n - sum(price_nh)
if (remaining > 0) {
  largest <- order(price_quotas - price_nh, decreasing = TRUE)[seq_len(remaining)]
  price_nh[largest] <- price_nh[largest] + 1
}
print(data.frame(Category = category_names, Population = Nh,
                 Price_sample = price_nh), row.names = FALSE)

# Exact systematic variance over every possible circular starting row.
price_means <- numeric(population_size)
for (start in seq_len(population_size)) {
  price_indices <- ((start - 1 + (0:(price_n - 1)) * price_k) %%
                      population_size) + 1
  price_means[start] <- mean(price[price_indices])
}

price_sys_var <- mean((price_means - mean(price))^2)
price_stratum_var <- sapply(strata, function(x) var(x$PRODUCT_PRICE))
price_strat_var <- sum((Nh / population_size)^2 *
                         (1 - price_nh / Nh) * price_stratum_var / price_nh)
price_srs_var <- (1 - price_n / population_size) * price_sd^2 / price_n
price_variances <- c(price_sys_var, price_strat_var, price_srs_var)

table3 <- data.frame(Design = table2$Model, Sample_Size = price_n,
                     Variance = price_variances, SE = sqrt(price_variances))
print(table3, row.names = FALSE)
print(c(Stratified_variance_reduction_vs_systematic =
          100 * (1 - price_strat_var / price_sys_var),
        Stratified_variance_reduction_vs_SRS =
          100 * (1 - price_strat_var / price_srs_var)))
