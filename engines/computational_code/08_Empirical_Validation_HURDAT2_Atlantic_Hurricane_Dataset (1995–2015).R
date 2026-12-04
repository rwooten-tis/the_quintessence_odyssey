# =====================================================================
# TEMPORAL IMPLICIT STRUCTURES (TIS)
# 08_Empirical_Validation_HURDAT2_Atlantic_Hurricane_Dataset (1995–2015).R
# Source: https://www.nhc.noaa.gov/data/hurdat/hurdat2-1851-2022-050423.txt
# =====================================================================

# 1. Data Retrieval Pipeline
ReadDataFile <- function() {
  linesRead <- readLines("https://www.nhc.noaa.gov/data/hurdat/hurdat2-1851-2022-050423.txt")
  return(linesRead)
}

# 2. Data Extraction and Formatting
ExtractData <- function(linesRead) {
  n <- length(linesRead)
  dataList <- vector("list", n)
  
  for (i in 1:n) {
    clean_line <- gsub(" ", "", linesRead[i])
    dataList[[i]] <- strsplit(clean_line, ",")[[1]]
  }
  
  dName <- sapply(dataList, function(x) length(x) == 3)
  J <- which(dName)
  m <- length(J)
  K <- which(!dName)
  k <- length(K)
  
  stormName <- rep("", m)
  for (i in 1:m) {
    stormName[i] <- dataList[[J[i]]][2]
  }
  
  stormIndex <- rep(0, k)
  stormNames <- rep("", k)
  timeStampH <- rep("", k)
  hhmmH <- rep("", k)
  wind <- rep(0, k)
  pressure <- rep(0, k)
  Lat <- rep(0, k)
  Lon <- rep(0, k)
  
  stormCounter <- 1
  entryCounter <- 1
  nextName <- ""
  
  for (i in 1:n) {
    if (i %in% J) {
      nextName <- stormName[stormCounter]
      stormCounter <- stormCounter + 1
      next
    }
    stormIndex[entryCounter] <- stormCounter - 1
    stormNames[entryCounter] <- nextName
    timeStampH[entryCounter] <- dataList[[i]][1]
    hhmmH[entryCounter] <- dataList[[i]][2]
    wind[entryCounter] <- as.numeric(dataList[[i]][7])
    pressure[entryCounter] <- as.numeric(dataList[[i]][8])
    
    tempLatDir <- dataList[[i]][5]
    Lat[entryCounter] <- as.numeric(substr(tempLatDir, 1, nchar(tempLatDir) - 1))
    
    tempLonDir <- dataList[[i]][6]
    Lon[entryCounter] <- as.numeric(substr(tempLonDir, 1, nchar(tempLonDir) - 1))
    
    entryCounter <- entryCounter + 1
  }
  
  yearH <- as.numeric(substr(timeStampH, 1, 4))
  monthH <- as.numeric(substr(timeStampH, 5, 6))
  dayH <- as.numeric(substr(timeStampH, 7, 8))
  hourH <- as.numeric(substr(hhmmH, 1, 2))
  
  dateH <- as.Date(paste(yearH, monthH, dayH, sep = "-"), "%Y-%m-%d")
  timeLineH <- 24 * (dateH - as.Date("1995-01-01", "%Y-%m-%d") + hourH / 24)
  
  dataH <- data.frame(yearH, monthH, dayH, hourH, timeLineH, Lat, Lon, wind, pressure, stormNames, stormIndex)
  dataH <- dataH[dataH$yearH >= 1995 & dataH$yearH <= 2015, ]
  dataH$stormIndex <- dataH$stormIndex - min(dataH$stormIndex) + 1
  
  dataH$duration <- 0
  for (i in 1:nrow(dataH)) {
    dataH$duration[i] <- dataH$timeLineH[i] - min(dataH$timeLineH[dataH$stormIndex == dataH$stormIndex[i]])
  }
  
  statusSSWind <- ifelse(dataH$wind < 64, 0, ifelse(dataH$wind < 83, 1, ifelse(dataH$wind < 96, 2, ifelse(dataH$wind < 114, 3, ifelse(dataH$wind < 136, 4, 5)))))
  
  categoryStorm <- rep(0, nrow(dataH))
  for (i in 1:nrow(dataH)) {
    categoryStorm[i] <- max(statusSSWind[dataH$stormIndex == dataH$stormIndex[i]])
  }
  
  dataH$status <- statusSSWind
  dataH$category <- categoryStorm
  names(dataH) <- c("year", "month", "day", "hour", "timeline", "latitude", "longitude", "wind", "pressure", "storm_name", "storm_index", "duration", "status", "category")
  
  return(dataH)
}

# Execute Data Pipeline
raw_lines <- ReadDataFile()
df <- ExtractData(raw_lines)
df <- subset(df, category >= 1 & status > 0)
df <- na.omit(df)

# 3. Model Execution: SRA vs. UMA vs. TIS
n <- nrow(df)
unity <- rep(1, n)
time <- as.numeric(df$timeline)

# Standard Regression Analysis (SRA)
model_sra <- lm(wind ~ pressure + I(pressure^2), data = df)
summary(model_sra)

# Spatiotemporal Unity Model Analysis (UMA)
model_uma <- lm(unity ~ -1 + wind + pressure + I(wind * pressure) + I(wind^2) + I(pressure^2), data = df)
summary(model_uma)
alpha_uma <- coef(model_uma)

A_uma <- rep(alpha_uma[4], n)
B_uma <- rep(alpha_uma[1], n) + alpha_uma[3] * df$pressure
C_uma <- alpha_uma[2] * df$pressure + alpha_uma[5] * (df$pressure)^2 - unity
D_uma <- B_uma^2 - 4 * A_uma * C_uma
D_uma[D_uma < 0] = 0

w_lower_uma <- (-B_uma - sqrt(D_uma)) / (2 * A_uma)
w_upper_uma <- (-B_uma + sqrt(D_uma)) / (2 * A_uma)
wind_est <- ifelse(abs(df$wind - w_lower_uma) < abs(df$wind - w_upper_uma), w_lower_uma, w_upper_uma)

# Temporal Implicit Structures (TIS / Chronos Loop)
model_tis <- lm(time ~ -1 + wind + pressure + I(wind * pressure) + I(wind^2) + I(pressure^2), data = df)
summary(model_tis)
alpha_tis <- coef(model_tis)

A_tis <- rep(alpha_tis[4], n)
B_tis <- rep(alpha_tis[1], n) + alpha_tis[3] * df$pressure
C_tis <- alpha_tis[2] * df$pressure + alpha_tis[5] * (df$pressure)^2 - predict(model_tis)
D_tis <- B_tis^2 - 4 * A_tis * C_tis
D_tis[D_tis < 0] = 0 

w_lower_tis <- (-B_tis - sqrt(D_tis)) / (2 * A_tis)
w_upper_tis <- (-B_tis + sqrt(D_tis)) / (2 * A_tis)
wind_est_tis <- ifelse(abs(df$wind - w_lower_tis) < abs(df$wind - w_upper_tis), w_lower_tis, w_upper_tis)


# 4. Evaluation Metrics
print_report <- function(){
  cat("#-------------------------------------------------\n")
  cat("# STANDARD REGRESSION ANALYSIS\n")
  cat("#-------------------------------------------------\n")
  cat("MODEL:       \t w = 1 + p + p^2\n")
  cat("RMSE:        \t", mean(summary(model_sra)$residuals),"\n")
  cat("R-square:    \t", summary(model_sra)$r.square,"\n")
  cat("Cor(Est,Obs):\t", cor(predict(model_sra), df$wind),"\n")
  cat("#-------------------------------------------------\n")
  cat("# UNITY MODEL ANALYSIS\n")
  cat("#-------------------------------------------------\n")
  cat("MODEL:       \t 1 = w + p + w*p + w^2 + p^2\n")
  cat("RMSE:        \t", mean(summary(model_uma)$residuals),"\n")
  cat("R-square:    \t", summary(model_uma)$r.square,"\n")
  cat("Cor(Est,Obs):\t", cor(wind_est, df$wind),"\n")
  cat("#-------------------------------------------------\n")
  cat("# TEMPORAL IMPLICIT STRUCTURE\n")
  cat("#-------------------------------------------------\n")
  cat("MODEL:       \t t = w + p + w*p + w^2 + p^2\n")
  cat("RMSE:        \t", mean(summary(model_tis)$residuals),"\n")
  cat("R-square:    \t", summary(model_tis)$r.square,"\n")
  cat("Cor(Est,Obs):\t", cor(wind_est_tis, df$wind))
}

print_report()
