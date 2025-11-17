# Lab 9: Spectral Analysis of Time Series
# Analysis of rows 1001-1500 from sample9.csv

library(ggplot2)

# task 1: read dataset and filter individual dataset
data <- read.csv("sample9.csv")
ts_data <- data$V1[1001:1500]
ts_object <- ts(ts_data)

cat("Time series length:", length(ts_object), "\n")
cat("First few values:", head(ts_object), "\n")

# task 2: plot of time series
png("time_series_plot.png", width=800, height=600)
plot(ts_object, type="l", main="Time Series Plot (Rows 1001-1500)", 
     xlab="Time", ylab="Value", col="blue", lwd=1.5)
grid()
dev.off()

png("time_series_plot_with_points.png", width=800, height=600)
plot(ts_object, type="o", main="Time Series Plot with Points (Rows 1001-1500)", 
     xlab="Time", ylab="Value", col="blue", pch=20, cex=0.5)
grid()
dev.off()

# task 3: estimate the mean of time series
ts_mean <- mean(ts_object)
cat("\nMean of time series:", ts_mean, "\n")

ts_variance <- var(ts_object)
ts_sd <- sd(ts_object)
cat("Variance of time series:", ts_variance, "\n")
cat("Standard deviation of time series:", ts_sd, "\n")

# task 4: plot auto-covariance and auto-correlation function
png("acf_plot.png", width=800, height=600)
acf(ts_object, main="Auto-Correlation Function (ACF)", 
    lag.max=50, col="blue", lwd=2)
dev.off()

png("acovf_plot.png", width=800, height=600)
acf(ts_object, type="covariance", main="Auto-Covariance Function", 
    lag.max=50, col="darkgreen", lwd=2)
dev.off()

# task 5: plot periodogram and spectral density estimates
png("periodogram_log_scale.png", width=800, height=600)
spectrum(ts_object, main="Periodogram (Log Scale)", 
         col="blue", lwd=2)
dev.off()

png("periodogram_linear_scale.png", width=800, height=600)
spectrum(ts_object, log="no", main="Periodogram (Linear Scale)", 
         col="blue", lwd=2)
dev.off()

png("spectral_density_ar_log.png", width=800, height=600)
spectrum(ts_object, method="ar", main="Spectral Density - AR Method (Log Scale)", 
         col="red", lwd=2)
dev.off()

png("spectral_density_ar_linear.png", width=800, height=600)
spectrum(ts_object, method="ar", log="no", 
         main="Spectral Density - AR Method (Linear Scale)", 
         col="red", lwd=2)
dev.off()

png("comparison_log_scale.png", width=800, height=600)
spec1 <- spectrum(ts_object, plot=FALSE)
spec2 <- spectrum(ts_object, method="ar", plot=FALSE)
plot(spec1, log="dB", main="Comparison: Periodogram vs AR Spectral Density (Log Scale)",
     col="blue", lwd=2, ylim=range(c(spec1$spec, spec2$spec)))
lines(spec2$freq, spec2$spec, col="red", lwd=2)
legend("topright", legend=c("Periodogram", "AR Method"), 
       col=c("blue", "red"), lwd=2)
dev.off()

png("comparison_linear_scale.png", width=800, height=600)
plot(spec1$freq, spec1$spec, type="l", log="", 
     main="Comparison: Periodogram vs AR Spectral Density (Linear Scale)",
     xlab="Frequency", ylab="Spectral Density", col="blue", lwd=2,
     ylim=range(c(spec1$spec, spec2$spec)))
lines(spec2$freq, spec2$spec, col="red", lwd=2)
legend("topright", legend=c("Periodogram", "AR Method"), 
       col=c("blue", "red"), lwd=2)
grid()
dev.off()
