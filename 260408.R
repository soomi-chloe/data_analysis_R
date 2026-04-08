Bacteria <- read.table("./datasets/Bacteria.txt", sep = "\t", header = TRUE)
head(Bacteria, 5)

# violation of linearity
par(mar = c(3, 3, 2, 1)) # 마진 줄이기
plot(N_t ~ t, data = Bacteria, pch = 19)
# pch = 19 안해도 됨!
# 이 그림은 outlier 양끝을 이어봤을때
# 설명이 부족하기에 선형성이 있다고 보기 힘듦

reg1 <- lm(N_t ~ t, data = Bacteria)
summary(reg1)
# t가 1(6분) 증가할때마다 
# 박테리아 -19.46정도 증가한다.
# R-squared 즉 설명력이 80퍼
# 변수들도 유의미하다.

# 잔차분석이 필수, 꼭 체크
r <- rstandard(reg1)
# x변수와 잔차의 관계
plot(Bacteria$t, r, pch = 19) 
abline(h = c(-2, 0, 2), lty = 2)
# 보면 대체적으로 문제가 있는
# 잔차에서는 아무런 패턴도 읽히지 않아야
# 현재 명확한 2차곡선의 형태여서 문제가 있음
# 현재 Nt = B0+B1*t+e(나머지)
# 이 e(나머지)들만으로 그래프 그린건데
# 이차곡선이,, 저 이차곡선이 
# 앞의 선형성에 반영되지 않았다는 증거

# 실제적으로 설명력이 좋았지만 
# 선형에 이차함수가 적용되지 않았다는 증거
# 적절한 모형이 아니다.

# after log-transformation
Bacteria$ln.N_t <- log(Bacteria$N_t)
plot(ln.N_t ~ t, data = Bacteria, pch = 19)

reg2 <- lm(ln.N_t ~ t, data = Bacteria)
summary(reg2)

r <- rstandard(reg2)
plot(Bacteria$t, r, pch = 19)
abline(h = c(-2, 0, 2), lty = 2)
# 아까와 달리 +-2사이에 존재
# 랜덤성 있게 특정한 모양이 안보임
# 이제 형태가 좋으니 reg2 summary를 들여다보러,,~

# EEO.txt
EEO <- read.table("./datasets/EEO.txt", sep = "\t", header = TRUE)
head(EEO, 5)

reg <- lm(ACHV ~ FAM+PEER+SCHOOL, data = EEO)
summary(reg)
# 전제 p-value가 유의미하지만, 
# r-squared값이 별로
# 세 변수들의 p-value가 유의미x
# 제 역할을 하는게 x변수가 없다.
# 다중공산성 의심해야. 대부분 이 문제

cor(EEO)
# 대각선 위나 대각선 아래만 보면 됨
# cor이 너무 높음
# peer ≈ FAM ≈ SCHOOL

library(car)
vif(reg)
# vif = variance inflation factor
# 이 값이 10보다 크거나 같으면 다중공산성이 있다고 판단
# 다른 변수들과 corr이 높다.

# corr/vif/f->p-value(ok), t->p-value(낫오케이)
# 셋중하나 문제가 있으면
# 대부분 다중 공산성이 있다!!

# 해결책 중 하나,,
# 필요없는 변수를 빼도 괜찮다.

# fitted는 추정값 y hat
# rstandard는 잔차
plot(fitted(reg), rstandard(reg), pch = 19)
abline(h = c(-2, 0, 2), lty=2)
# 잔차상으로는 문제가 없다. 모형이 뭉뚱그려져있음
# 다만 모형상으로 문제가 있는 상황
# 잔차 하나만으로 안끝난다. (cuz 위의 설명력 등등) 
# 모형도 설명력있나 등등 ~ 봐야한다.

cor(EEO[c("FAM", "PEER", "SCHOOL")])
plot(EEO[c("FAM", "PEER", "SCHOOL")], pch = 19, cex = 1)
# 진짜 선형!!!

# Variable Selection
Supervisor <- read.table("./datasets/Supervisor.txt", sep = "\t", header = TRUE)
head(Supervisor, 5)

round(cor(Supervisor[c("X1", "X2", "X3", "X4", "X5", "X6")]), digits = 3)
reg <- lm(Y ~ X1+X2+X3+X4+X5+X6, data = Supervisor)
summary(reg)
# X1, X3만 포함할 것 같은?
# 아노바에서 배운 것 기억할것
# 결과보면 다중 공산성 있을 것 같은?

library(olsrr)
ols_vif_tol(reg)

forward <- ols_step_forward_p(reg, p_val = 0.3)
print(forward)
plot(forward)
# p_val을 뭐로 잡느냐에 따라 주관적으로,,,

backward <- ols_step_backward_p(reg, p_val = 0.3)
print(backward)
plot(backward)

stepwise <- ols_step_both_p(reg, p_enter = 0.3, p_val = 0.3)
print(stepwise)
plot(stepwise)
# x6, 즉 step3에서는 AIC가 증가함. So, 멈추는게 조음
# Anova sig 0이라 굿
# Parameter Estimates sig 다 굿. x6에서는 약간 양값이라 흠..
# x6까지 포함하라 하지만
# 교수라면 x1과 x3까지만 할듯
