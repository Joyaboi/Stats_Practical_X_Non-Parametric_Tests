####Rats####
library("sda")
rats

#####a)#####

wilcox.test(y ~ diet, data=rats)$p.value
#2 tailed p-value is [1] 0.05868668

(wilcox.test(y ~ diet, data=rats)$p.value)/2
#1 tailed p-value is [1] 0.02934334

#so the 1 tailed test is significant but the 2 tailed is not.

#####b)#####

rats

sample

rats$ranked.y <- rank(rats$y)
rats$ranked.y
rats

tapply(rats$ranked.y, rats$diet, mean)

#   A     B 
#13.05  7.95 
test.stat <- 13.05-7.95

outcome <- 1:1000
for(i in 1:1000){
  permuted_labels <- sample(rats$diet)
  outcome[i] <- with(rats,
                     mean(ranked.y[permuted_labels == "A"])-
                       mean(ranked.y[permuted_labels == "B"]))
}
table(outcome)/1000

hist(outcome, col = "white", main = "Null Distribution")
abline(v =test.stat, col = "red", lwd =2)

p.null <- mean(abs(outcome) >=abs(test.stat))
p.null

#[1] 0.051
#this is just outside significant

#####c)#####
rats

lm.without.x <- lm(y~diet, data = rats)
summary(lm.without.x)
confint(lm.without.x)

#It seems that diet b decreases growth rate by a pretty significant amount
#these are significant, if just a bit close to the edge
#The CI is relatively large, but definitely leans negative


lm.with.x <- lm(y~diet + x, data = rats)
summary(lm.with.x)
confint(lm.with.x)

#Including food intake drastically changes these results
#Suddenly, died seems very insignificant compared to food intake
#food intake has a positive effect on growth rate
#this is significant and has a small and positive CI
#compared to diet which has a huge p and small CI that overlaps with 0


####Darwin####

darwin

#####a)#####

darwin$difference <- darwin$cross-darwin$self
darwin$difference
darwin$sign <- sign(darwin$difference)
darwin$sign
sign.d <- sum(darwin$sign)
#11

binom.test(11, n=15)
#prob of success = 0.73333333

# Random +1 or -1
set.seed(123)  # optional, for reproducibility
darwin$random_sign <- sample(c(-1, 1), nrow(darwin), replace = TRUE)
random_sign.d <- sum(darwin$random_sign)
#1

binom.test(1, n=15)
#prob of success  = 0.06666666

#####b)
dbinom(11, size = 15, prob = 0.73333333)
#p = 0.22767

dbinom(1, size = 15, prob = 0.0666666)
#p = 0.38