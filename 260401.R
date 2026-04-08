Supervisor <- read.table("./datasets/Supervisor.txt", sep = "\t", header = TRUE)
head(Supervisor, 5)

reg <- lm(Y ~ ., data = Supervisor)
reg <- lm(Y ~ X1+X2+X3+X4+X5+X6, data = Supervisor)
# 둘다 같은 방식
?lm
# Value : 자동으로 생성되어 저장되는 값

reg$coef # hat추정 계수
reg$fitted # hat계수들로 추정했을때의 값
reg$res # y-(hat_y) : 잔차 계산하기
summary(reg)
confint(reg, level=0.95) #각각의 hat들의 신뢰구간 첫과 끝

# summary
# (참고)1. coef에서 .은 유의수준 0.05로 설정할때 유의미하다는 뜻

# (step1)2. R-squared: 모형 설명량. 여기서는 0.66~정도 설명한다.
# (step2)3. F-statistic : H0은 모형이 적합X, H1은 모형 적합
# F~에서는 p-value만 보면 됨. 1.24e-05는 1.24*10^-5<0.05 -> 모형 적합
# R-squared와 f-stat에서 0.05보다 작아야 유의미함

# Coeff에서 estimate는 B-hat
# 10.78+0.61X1-0.07X2+~X6이라는 모형이 설명률이 66.28프로
# 추가 해석 : 하나의 변수를 나머지 변수들을 통제한 상황에서 1 증가하면,
# 그 변수의 계수만큼 값이 증가한다.
# (step3)유의수준a를 0.05라고 설정하면
# X2에서 Pr이 0.59~여서 0.05(a)보다 커서 H0은 기각x. H0: B2=0 
# 나머지 변수들도 똑같이 Pr 보기.

# (추가) confint_ 신뢰구간
# X1의 신뢰구간안에 0이 없어서 h1!=0
# X2의 신뢰구간안에 0이 있어서 가능성이 있음
# 신뢰구간을 봐도 유의미한 변수 파악 가능


if(!require("olsrr")) install.packages("olsrr")
library(olsrr)
ols <- ols_regress(Y ~ ., data = Supervisor)
print(ols)

ols$betas
ols$std_errors
ols$rsq

reg1 <- lm(Y ~ X1+X2+X3+X4+X5+X6, data = Supervisor)
reg0 <- lm(Y ~ X1+X3, data = Supervisor)
anova(reg0, reg1)
#anova_모형 비교
# 분산분석과 다름!! aov_3개 그룹 비교
# Pr만 볼거다. Pr <-.05보다 크다. H0기각x
# H0 : b2=b4=b5=b6=0, H1 : x










# Hamilton Data
Hamilton <- read.table("./datasets/Hamilton.Data.txt", sep = "\t", header = TRUE)
head(Hamilton, 5)

reg <- lm(Y ~ X1+X2, data = Hamilton)
Y.hat <- fitted(reg)
e <- residuals(reg)
h <- hatvalues(reg)
r <- rstandard(reg) # 표준화된 잔차
rs <- rstudent(reg)
resid <- data.frame(Hamilton, Y.hat, e, h, r, rs)

plot(Hamilton[c("Y", "X1", "X2")], pch = 19, cex = 1)
cor <- cor(Hamilton[c("Y", "X1", "X2")])

# 1. qqplot
qqnorm(resid$r, ylim = c(-3,3))
qqline(resid$r, lwd = 1, col = "red")
# 이 정도면 정규성 만족

# 2. resid vs X
plot(r ~ X1, data = resid, pch = 19)
# 랜덤 패턴인게 굿
abline(h = c(-2, 0, 2), lty=2)
# 수평선 하나 긋기. -2,0,2에 대해 선긋기
# 이 plot은 크게 벗어나는게 없는거임
plot(r ~ X2, data = resid, pch = 19)
abline(h = c(-2,0,2), lty=2)

# 3. resid vs fitted
plot(r ~ Y.hat, data = resid, pch = 19)
abline(h = c(-2,0,2), lty=2)



# Qualitative Predictors
# Salary.Survey.txt
Salary <- read.table("./datasets/Salary.Survey.txt", sep = "\t", header = TRUE)
head(Salary, 5)

summary(Salary)
(cor <- cor(Salary))

install.packages("corrplot")
library(corrplot)
corrplot(cor, method = "number", number.digits = 3)

str(Salary)
reg <- lm(S ~ X+as.factor(E)+as.factor(M), data = Salary)
# 모형을 돌릴때만, E와 M을 카테고리로 받아들여줘
summary(reg)
# as.factor(E)2  3144.04     361.97   8.686 7.73e-11 ***
# as.factor면 기준선1에 비해 2가 얼만큼 증가한다~로
# X는 E=1을 baseline으로 잡았다.
# 그때에 기준선 1에 비해 E=2가 얼만큼,,~ Estimate Std가 3144.04rk wmdrkgksek.
# as.factor(E)3은 E1에 비해*** 2996.21이 증가한다
# as.factor(M)1은 M0에 비해 6883.53이 증가한다.

# baseline을 바꾸고 싶다?
E1 <- as.numeric(Salary$E ==1)
E2 <- as.numeric(Salary$E ==2)
E3 <- as.numeric(Salary$E ==3)
Salary <- cbind(Salary, E1, E2, E3)
head(Salary, 5)

# X3 중심으로 보고 싶다
reg2 <- lm(S ~ X+E1+E2+as.factor(M), data = Salary) #regression
summary(reg2)
