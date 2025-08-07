install.packages("languageserver")

## 제1유형
getwd()
setwd("./WORK/CERTI")
a <- read.csv(file="./DATA/mtcars.csv", header=TRUE)
str(a)
a["qsec"]

min_a <- min(a["qsec"], na.rm=FALSE)
max_a <- max(a["qsec"], na.rm=FALSE)

min_a
max_a

normalize <- function(x){
  return((x-min(x))/(max(x)-min(x)))
}

a$norm <- normalize(a["qsec"])
##a$norm
##a[a$norm > 0.5]
a$norm
