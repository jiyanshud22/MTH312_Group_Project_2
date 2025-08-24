library(dplyr)
predict_curve <- function(dat) 
{
  colnames(dat)[1:2] <- c("X", "Y")
  
  # Calculate geometric features
  dat <- dat %>% mutate(
    # Distance between two consecutive points
    dist = sqrt((lead(X) - X)^2 + (lead(Y) - Y)^2),
    
    # Angle between three consecutive points
    ang = abs(ifelse(
      (atan2(lead(Y) - Y, lead(X) - X) - atan2(Y - lag(Y), X - lag(X))) > pi,
      (atan2(lead(Y) - Y, lead(X) - X) - atan2(Y - lag(Y), X - lag(X))) - 2 * pi,
      atan2(lead(Y) - Y, lead(X) - X) - atan2(Y - lag(Y), X - lag(X))
    )),
    
    # Radius of circumscribed circle
    rad = ifelse(
      !is.na(lag(X)) & !is.na(lead(X)),
      sqrt((lead(X) - X)^2 + (lead(Y) - Y)^2) / (2 * sin(ang / 2)),
      NA
    )
  )
  
  # Set thresholds based on distance between points
  avg_dist <- mean(dat$dist, na.rm = TRUE)
  
  if (avg_dist < 11) 
  {
    ang_thresh <- 0.685  
    rad_thresh <- 516  
  } 
  else 
  {
    ang_thresh <- 0.803 
    rad_thresh <- 708   
  }
  
  dat <- dat %>% mutate(
    Curve = ifelse(
      !is.na(dist) & !is.na(ang) & !is.na(rad) &
        ang <= ang_thresh & rad <= rad_thresh,
      1, # Part of the curve
      0  # Not part of the curve
    )
  )
  out <- list(predict = dat %>% select(X, Y, Curve))
  return(out)
}
