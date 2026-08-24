data(airquality)
x<-airquality
x
head(x)

#understand the data set
str(x)
dim(x)
nrow(x)
ncol(x)

#summary statics
summary(x)
mean(airquality$Temp, na.rm = TRUE)
median(airquality$Temp, na.rm = TRUE)
min(airquality$Temp, na.rm = TRUE)
max(airquality$Temp, na.rm = TRUE)

#missing value
is.na(airquality)
colSums(is.na(airquality))
sum(is.na(airquality))

#make clean
aq_clean <- airquality
median(airquality$Ozone, na.rm = TRUE)
aq_clean$Ozone[is.na(aq_clean$Ozone)] <- median(aq_clean$Ozone, na.rm = TRUE)

median(aq_clean$Solar.R, na.rm = TRUE)
aq_clean$Solar.R[is.na(aq_clean$Solar.R)] <- median(aq_clean$Solar.R, na.rm = TRUE)

colSums(is.na(aq_clean))
dim(aq_clean)

#plotting
boxplot(aq_clean$Ozone,
        main = "Boxplot of Ozone",
        ylab = "Ozone")

Q1 <- quantile(aq_clean$Ozone, 0.25)
Q3 <- quantile(aq_clean$Ozone, 0.75)

IQR_value <- IQR(aq_clean$Ozone)

lower <- Q1 - 1.5 * IQR_value
upper <- Q3 + 1.5 * IQR_value

lower
upper

aq_clean$Ozone[aq_clean$Ozone < lower |
                 aq_clean$Ozone > upper]

boxplot(aq_clean[, c("Ozone", "Solar.R", "Wind", "Temp")],
        main = "Boxplots of Air Quality Variables")

#normalization for text data
min_max <- function(x) {
  (x - min(x)) / (max(x) - min(x))
}

aq_normalized <- aq_clean

aq_normalized$Ozone <- min_max(aq_normalized$Ozone)
aq_normalized$Solar.R <- min_max(aq_normalized$Solar.R)
aq_normalized$Wind <- min_max(aq_normalized$Wind)
aq_normalized$Temp <- min_max(aq_normalized$Temp)

head(aq_normalized)
summary(aq_clean[, c("Ozone", "Solar.R", "Wind", "Temp")])
summary(aq_normalized[, c("Ozone", "Solar.R", "Wind", "Temp")])

#categorical encoding
class(aq_clean$Month)
aq_clean$Month <- as.factor(aq_clean$Month)
class(aq_clean$Month)
class(aq_normalized)
levels(aq_clean$Month) <- c(
  "May",
  "June",
  "July",
  "August",
  "September"
)
head(aq_clean$Month)
levels(aq_clean$Month)
table(aq_clean$Month)
str(aq_clean)
str(aq_normalized)

#correlation
cor_matrix <- cor(
  aq_clean[, c("Ozone", "Solar.R", "Wind", "Temp")]
)

cor_matrix

#plot
plot(
  aq_clean$Temp,
  aq_clean$Ozone,
  main = "Ozone vs Temperature",
  xlab = "Temperature",
  ylab = "Ozone",
  pch = 19
)

hist(
  aq_clean$Ozone,
  main = "Distribution of Ozone",
  xlab = "Ozone",
  breaks = 10
)

boxplot(
  Ozone ~ Month,
  data = aq_clean,
  main = "Ozone Concentration by Month",
  xlab = "Month",
  ylab = "Ozone"
)

