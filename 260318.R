# 예제
sampleScores <- c(12,9,7,10,11,15,16,8,9,12)
sampleScores

# BSDA 패키지 불러오기
install.packages("BSDA")
library(BSDA)


z.test(x=sampleScores, mu=13, sigma.x=3)
# z.test() 함수는 단일 표본의 평균이 특정 값과 다른지 검정하는 함수입니다.
# x: 검정할 데이터 벡터입니다.
# default parameter는 0.5입니다.

# 대부분은 모집단을 모르기에 t.test씀
t.test(x=sampleScores, mu=13)
# t.test() 함수는 단일 표본의 평균이 특정 값과 다른지 검정하는 함수입니다.
# x: 검정할 데이터 벡터입니다.

# 아래 경로 입력 방법 모르면
# ch13ds1 <- read.csv(file.choose())

ch13ds1 <- read.csv("./datasets/ch13ds1.csv")

View(ch13ds1)

t.test(MemoryTest ~ Group, data = ch13ds1, var.equal = TRUE)
# 숫자 ~ 그룹(이 그룹으로 나누겠다)
# t.test() 함수는 두 그룹 간의 평균 차이를 검정하는 함수입니다.

memory <- boxplot(MemoryTest ~ Group, data = ch13ds1,
                  main = "Memory Test Scores",
                  xlab = "Groups", ylab = "Scores")
memory$stats
# 확인하는 습관 들이기
# 차이가 없긴 하지만 분포가 적어도 
# 안정적으로 나오게 되었다고 결론 내려도 괜찮음

# leveneTest() 함수는 그룹 간의 분산이 동일한지 검정하는 함수입니다.
library(car)
leveneTest(MemoryTest ~ as.factor(Group), data = ch13ds1)

t.test(MemoryTest ~ Group, data = ch13ds1, var.equal = FALSE)
# var.equal = FALSE가 default값이므로 생략 가능


ch14ds1 <- read.csv("./datasets/ch14ds1.csv")
sd(ch14ds1$Pretest)
plot(ch14ds1$Pretest, ch14ds1$Posttest,
     xlab = "Pretest", ylab = "Posttest",
     main = "Pretest and Posttest Reading Achievement Scores")
cor(ch14ds1$Pretest, ch14ds1$Posttest)

t.test(ch14ds1$Posttest, ch14ds1$Pretest, paired = TRUE,
       alternative = "greater")

