ch15ds1 <- read.csv("./datasets/ch15ds1.csv")

library(psych)

describeBy(ch15ds1$Language.Score, group = ch15ds1$Group)

# H0: u1=u2=u3
m1 <- aov(Language.Score ~ Group, data = ch15ds1)

# ch15ds1을 boxplot으로 보기
boxplot(Language.Score ~ Group, data = ch15ds1)

summary(m1)

# aov 결과가 유의미한 **로 많이 다르다고 하면 수행
# H0: u3-u2=0, u1-u2=0, u1-u3=0
TukeyHSD(m1)
# 0.05와 비교해서 첫번째 두번째 가설은 맞다. 
# 세번째는 틀리다


ch16ds1 <- read.csv("./datasets/ch16ds1.csv")
View(ch16ds1)

library(psych)

describeBy(ch16ds1$Loss, 
           group = list(ch16ds1$Treatment, ch16ds1$Gender))

# *는 상호작용효과를 보기 위함
# H0: u고=u저// u남=u여// u고,남=u고,여,=u저,남=u저,여
# u고=u저 한개만 보고 싶으면 t test
m2 <- aov(Loss ~ Treatment + Gender + Treatment*Gender, 
          data = ch16ds1)

summary(m2)
# u고,남=u고,여,=u저,남=u저,여만 기각!!
# 그럼 이이 =중 어디가 왜 다를까??
# fixed~부터는 꾸며주는용 코드드

interaction.plot(x.factor = ch16ds1$Treatment,
                 trace.factor = ch16ds1$Gender,
                 response = ch16ds1$Loss,
                 fixed = TRUE,
                 leg.bty = "b",
                 xlab = "Treatment",
                 ylab = "Weight Loss",
                 trace.label = "Gender",
                 ylim = c(60,85))

# 구체적으로 어디가 차이가 있는지 알고 싶다면
# 두그룹 비교, 세그룹 비교..
# 현실에서는 많이 쓰이는 비교
TukeyHSD(m2)

# 연관성 분석

# data 입력
income <- c(182, 213, 203, 154, 138, 110)
level <- c("1.low", "2.middle", "3.high", "1.low", "2.middle", "3.high")
opinion <- c("1.yes", "1.yes", "1.yes", "2.no", "2.no", "2.no")

# table 형태로 변경
sample.table <- xtabs(income ~ opinion + level)
sample.table

## gmodels~ CrosstTable은 넘겨도 됨. 
# 실제로 안볼것 같음
# 분할표 검정을 위해..
# install.packages("gmodels")
library(gmodels)

# Contingecy Table 검정
CrossTable(sample.table, expected = TRUE)

# 카이제곱 검정
# 귀무가설 : 연관성이 없다(두 변수가 독립)
chisq.test(sample.table)


# data 입력
# 어떤 그룹에서 투표율이 높아지나~
# 다 문자인데 어떻게 분석하지?
# 여전히 chisq로 할거다는 확신만 있으면 됨.
ch19ds2 <- read.csv("./datasets/ch19ds2.csv")

# 귀무가설: Group 여부가 Vote에 영향 안준다.
# 두그룹간에 연관성이 없다.
chisq.test(ch19ds2$Gr, ch19ds2$Vote)
# 결론: 영향 안준다.

# 데이터를 봤을때 무슨 분석을 해야할지만 딱 떠올릴수있게**
# 숫자면 cor, 문자면 chisq



