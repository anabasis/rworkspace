# 주어진 데이터는 고혈압 환자 치료 전후의 혈압이다. 해당 치료가 효과가 있는지 대응(쌍체)표본 t-검정을 진행하시오

# - 귀무가설(H0):  μ >= 0
# - 대립가설(H1):  μ < 0
# - μ = (치료 후 혈압 - 치료 전 혈압)의 평균
# 유의수준: 0.05

# 1. μ의 표본평균은?(소수 둘째자리까지 반올림)
# 2. 검정통계량 값은?(소수 넷째자리까지 반올림)
# 3. p-값은?(소수 넷째자리까지 반올림)
# 4. 가설검정의 결과는? (유의수준 5%)
getwd()
df <- read.csv("./DATA/high_blood_pressure.csv", header=TRUE)

str(df)
df

# pre 사전
# post 사후

## 등분산성 정규성

var.test(df$bp_post, df$bp_pre)
# F test to compare two variances
# data:  df$bp_post and df$bp_pre
# F = 1.809, num df = 119, denom df = 119, p-value = 0.001359
# alternative hypothesis: true ratio of variances is not equal to 1
# 95 percent confidence interval:
#  1.260739 2.595634
# sample estimates:
#  ratio of variances 
# 1.808982 
#------------------------------------------------------------
# p-value : 0.001359 < 0.05  대립가설 H1 채택
# 등분산 가설검정 
#  H0:두 집단의 분산은 같다. 
#  H1 :두 집단의 분산은 다르다. 

## 단일표본 t-test

# 사후 평균
mean(df$bp_post)
# 157.5333

t.test(df$bp_post, alternative="greater", mu= 150, conf.level=0.95)

# One Sample t-test
# data:  df$bp_post
# t = 4.4953, df = 119, p-value = 8.116e-06
# alternative hypothesis: true mean is greater than 150
# 95 percent confidence interval:
#   154.7552      Inf
# sample estimates:
#   mean of x 
# 157.5333 
#------------------------------------------------------------
# p-value : 8.116e-06 < 0.05  대립가설 H1 채택
# 등분산 가설검정 
#  H0: 평균은 150과 같다
#  H1 : 평균은 150보다 크다


## 대응표본 t-test(paired t-test)
shapiro.test(df$bp_post)
shapiro.test(df$bp_pre)

#result <- t.test(df$bp_post, df$bp_pre, paired=TRUE, alternative="less")
result <- t.test(df$bp_post, df$bp_pre, paired=TRUE)

summary(result)
result

print(round(as.numeric(result$estimate), 2))
print(round(as.numeric(result$statistic), 4))
print(round(result$p.value, 4))

# Paired t-test
# data:  df$bp_post and df$bp_pre
# t = -3.0002, df = 119, p-value = 0.003287
# alternative hypothesis: true mean difference is not equal to 0
# 95 percent confidence interval:
#   -10.153579  -2.079754
# sample estimates:
#   mean difference 
# -6.116667 
#------------------------------------------------------------
# p-value : 0.003287 < 0.05  대립가설 H1 채택
# 등분산 가설검정 
#  H0: 평균간의 차이가 없다
#  H1 : 평균간의 차이가 있다


## 독립표본 t-test(indenpendent two sample t-test)

#   1. 두 개의 표본이 서로 관련이 없는 서로 다른 집단에서 추출이 되어야 합니다. 
#      ( 간혹 설문을 하면서 반분법을 사용하여 나누기도 합니다)
#   2. 표본 간에는 아무런 관계가 없어야 합니다 
# 자동차의 기어종류(오토/수동)에 따라서 mpg의 차이가 유의한지 T검정
summary(mtcars)

#유형 1 문법: t.test(group 1의 관측치, group2의 관측치, t-test 유형, 신뢰범위)
t.test(mtcars[mtcars$am==0,1 ], mtcars[mtcars$am==1, 1],  paired =FALSE, var.equal = TRUE, conf.level = 0.95)
                           
# Two Sample t-test
# data:  mtcars[mtcars$am == 0, 1] and mtcars[mtcars$am == 1, 1]
# t = -4.1061, df = 30, p-value = 0.000285
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -10.84837  -3.64151
# sample estimates:
#   mean of x mean of y 
# 17.14737  24.39231


#유형 2 문법: t.test(관측치~집단 구분 기준, 데이터프레임, t-test 유형, 신뢰범위)
t.test(mpg ~ am, data=mtcars, var.equal=TRUE, conf.level = 0.95) 

# Two Sample t-test
# data:  mpg by am
# t = -4.1061, df = 30, p-value = 0.000285
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -10.84837  -3.64151
# sample estimates:
#   mean in group 0 mean in group 1 
# 17.14737        24.39231 


#########################################################################################

# 어떤 특정 약물을 복용한 사람들의 평균 체온이 복용하지 않은 사람들의 평균 체온과 유의미하게 다른지 검정해보려고 합니다.
# 가정: 약물을 복용한 그룹과 복용하지 않은 그룹의 체온 데이터가 각각 주어져 있다고 가정합니다.
# 각 그룹의 체온은 정규분포를 따른다고 가정합니다.

# 가설 설정
# H0(귀무가설): 약물을 복용한 그룹과 복용하지 않은 그룹의 평균 체온은 유의미한 차이가 없다.
# H1(대립가설): 약물을 복용한 그룹과 복용하지 않은 그룹의 평균 체온은 유의미한 차이가 있다.

group1 <- c(36.8, 36.7, 37.1, 36.9, 37.2, 36.8, 36.9, 37.1, 36.7, 37.1)
group2 <- c(36.5, 36.6, 36.3, 36.6, 36.9, 36.7, 36.7, 36.8, 36.5, 36.7)

result <- t.test(group1, group2)
result
cat("검정통계량 (t-statistic) : " , result$statistic)
cat("P-value : " , result$p.value)

# 유의성 검정
alpha <- 0.05

if(result$p.value < alpha){
  print("귀무가설을 기각, 약물을 복용한 그룹과 복용하지 않은 그룹의 평균 체온은 유의미한 차이가 있음")
}else{
  print("귀무가설을 채택, 약물을 복용한 그룹과 복용하지 않은 그룹의 평균 체온은 유의미한 차이가 없음")
}

#########################################################################################

# 다음은 22명의 학생들이 국어시험에서 받은 점수이다. 학생들의 평균이 75보다 크다고 할 수 있는가?
#   귀무가설(H0): 모평균은 mu와 같다. (μ = mu), 학생들의 평균은 75이다
#   대립가설(H1): 모평균은 mu보다 크다. (μ > mu), 학생들의 평균은 75보다 크다
# 가정:
#   모집단은 정규분포를 따른다.
#   표본의 크기가 충분히 크다.
# 검정통계량, p-value, 검정결과를 출력하시오

# 데이터
scores <- c(75, 80, 68, 72, 77, 82, 81, 79, 70, 74, 76, 78, 81, 73, 81, 78, 75, 72, 74, 79, 78, 79)
mean(scores)

mu <- 75 # 예상 평균치
alpha <- 0.05 # 유의수준

result <- t.test(scores, mu=mu, alternative="greater")
result
# One Sample t-test
# data:  scores
# t = 1.7659, df = 21, p-value = 0.04598
# alternative hypothesis: true mean is greater than 75
# 95 percent confidence interval:
#   75.03718      Inf
# sample estimates:
#   mean of x 
# 76.45455 

print(result$statistic)
print(result$p.value)

if(result$p.value < alpha){
  print("귀무가설 기각, 모평균은 75보다 큽니다.")
}else{
  print("귀무가설 채택, 모평균은 75보다 크지 않습니다.")
}

#########################################################################################


# 세 가지 다른 교육 방법(A, B, C)을 사용하여 수험생들의 시험 성적을 개선시키는 효과를 평가하고자 한다. 30명의 학생들을 무작위로 세 그룹으로 배정하여 교육을 실시하였고, 시험을 보고 성적을 측정하였습니다. 다음은 각 그룹의 학생들의 성적 데이터입니다.
#  귀무가설(H0): 세 그룹(A, B, C) 간의 평균 성적 차이가 없다.
#  대립가설(H1 또는 Ha): 세 그룹(A, B, C) 간의 평균 성적 차이가 있다.
#  일원배치법을 수행하여 그룹 간의 평균 성적 차이가 있는지 검정하세요
# f값 (소수 둘째자리)
# p값 (소수 여섯째자리)
# 검정결과 출력

# 데이터
group_A <- c(85, 92, 78, 88, 83, 90, 76, 84, 92, 87)
group_B <- c(79, 69, 84, 78, 79, 83, 79, 81, 86, 88)
group_C <- c(75, 68, 74, 65, 77, 72, 70, 73, 78, 75)

y <- c(group_A, group_B, group_C)
x <- rep(c("A", "B", "C"), each = 10)
y
x

# 일원배치법 수행
result <- aov(y ~ x)
result

# Call: aov(formula = y ~ x)
# Terms:
#   x Residuals
# Sum of Squares  834.2     667.0
# Deg. of Freedom     2        27
# Residual standard error: 4.970282
# Estimated effects may be unbalanced

# 요약 정보 출력
summary(result)
result


# Df Sum Sq Mean Sq F value   Pr(>F)    
# x            2  834.2   417.1   16.88 1.75e-05 ***
#   Residuals   27  667.0    24.7                     
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


# F 값과 p 값 출력
f_value <- summary(result)[[1]][["F value"]][[1]]
p_value <- summary(result)[[1]][["Pr(>F)"]][[1]]

# F-value
print(f_value)

# p-value
print(format(round(p_value,6), scientific=FALSE))
[1] 16.88411
[1] "0.000018"
