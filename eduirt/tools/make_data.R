# EduIRT 예제 데이터 생성 (mirt::simdata). 실행: Rscript tools/make_data.R  (src/eduirt 폴더에서)
library(mirt)
set.seed(20261205)
# 1) 2요인 이분 20문항 (F1: item_01~10, F2: item_11~20, 요인 상관 .5), 600명
a <- matrix(0, 20, 2); a[1:10, 1] <- runif(10, 0.9, 2.0); a[11:20, 2] <- runif(10, 0.9, 2.0)
d <- rnorm(20, 0, 1)
X <- simdata(a, d, 600, itemtype = "2PL", sigma = matrix(c(1, .5, .5, 1), 2))
colnames(X) <- sprintf("item_%02d", 1:20)
write.csv(as.data.frame(X), "data/irt_2factor.csv", row.names = FALSE)
# 2) DIF: 이분 20문항, 기준(group 0) 500·초점(group 1) 500, 초점 집단 평균 -0.3
#    item_05 균일 DIF(초점에 0.8 어려움), item_12 비균일 DIF(초점 변별도 절반)
a <- matrix(runif(20, 0.8, 2.0)); d <- matrix(rnorm(20, 0, 1))
a2 <- a; d2 <- d; d2[5] <- d[5] - 0.8; a2[12] <- a[12] * 0.5
Xr <- simdata(a, d, 500, itemtype = "2PL")
Xf <- simdata(a2, d2, 500, itemtype = "2PL", mu = -0.3)
Y <- as.data.frame(rbind(Xr, Xf)); colnames(Y) <- sprintf("item_%02d", 1:20)
Y$group <- rep(c(0L, 1L), each = 500)  # 0 = 기준, 1 = 초점
write.csv(Y, "data/irt_dif.csv", row.names = FALSE)
cat("done\n")
# 3) 연계화·동등화 (NEAT): 기준 검사지 A = item_01~25, 새 검사지 B = item_16~40, 공통 item_16~25
#    A 집단 600명 θ ~ N(0, 1), B 집단 600명 θ ~ N(0.3, 1.1²). 치르지 않은 문항은 빈칸. form: 1 = A(기준), 2 = B(새)
set.seed(20261206)
a <- matrix(runif(40, 0.8, 2.0)); d <- matrix(rnorm(40, 0, 1))
XA <- simdata(a, d, 600, itemtype = "2PL")
XB <- simdata(a, d, 600, itemtype = "2PL", mu = 0.3, sigma = matrix(1.21))
XA[, 26:40] <- NA; XB[, 1:15] <- NA
L <- as.data.frame(rbind(XA, XB)); colnames(L) <- sprintf("item_%02d", 1:40)
L$form <- rep(1:2, each = 600)
write.csv(L, "data/irt_link.csv", row.names = FALSE, na = "")
# 4) CAT 문항 은행: 2PL 60문항, 1000명
set.seed(20261207)
a <- matrix(rlnorm(60, 0.2, 0.25)); d <- matrix(rnorm(60, 0, 1.2))
C <- as.data.frame(simdata(a, d, 1000, itemtype = "2PL")); colnames(C) <- sprintf("item_%02d", 1:60)
write.csv(C, "data/irt_bank60.csv", row.names = FALSE)
cat("link/bank done\n")
# 5) 설명적 IRT: 30학급 × 20명, Rasch 20문항. 성별(0/1)·사전점수가 θ에 영향, 학급 무선 절편(분산 .3)
#    문항 난이도 = −1.2 + 0.6·연산단계(1~3) + 0.5·그림(0/1) + 작은 오차 → LLTM 연습
set.seed(20261208)
cls <- rep(1:30, each = 20); u <- rnorm(30, 0, sqrt(.3))[cls]
gender <- rbinom(600, 1, .5); pre <- round(rnorm(600, 50, 10))
th <- u + 0.3 * gender + 0.04 * (pre - 50) + rnorm(600, 0, 0.8)
ops <- rep(1:3, length.out = 20); graph <- rep(c(0, 0, 1, 1), 5)
b <- -1.2 + 0.6 * ops + 0.5 * graph + rnorm(20, 0, 0.15)
E <- as.data.frame(simdata(matrix(1, 20), matrix(-b), 600, itemtype = "2PL", Theta = matrix(th)))
colnames(E) <- sprintf("item_%02d", 1:20)
E$class <- cls; E$gender <- gender; E$pretest <- pre
write.csv(E, "data/irt_explain.csv", row.names = FALSE)
cat("연산 =", paste(ops, collapse = ","), "\n그림 =", paste(graph, collapse = ","), "\n",
    file = "data/irt_explain_design.txt")
# 6) 혼합 IRT: 2잠재 집단(65% / 35%), 집단 2는 item_01~10이 1만큼 어렵고 item_11~20이 1만큼 쉬움(다른 학습 경로)
set.seed(20261209)
a <- matrix(runif(20, 0.9, 1.8)); d1 <- matrix(rnorm(20, 0, 0.8)); d2 <- d1; d2[1:10] <- d2[1:10] - 1.2; d2[11:20] <- d2[11:20] + 1.2
M <- as.data.frame(rbind(simdata(a, d1, 650, itemtype = "2PL"), simdata(a, d2, 350, itemtype = "2PL")))
colnames(M) <- sprintf("item_%02d", 1:20)
M$true_class <- rep(1:2, c(650, 350))
write.csv(M[sample(nrow(M)), ], "data/irt_mixture.csv", row.names = FALSE)
cat("explain/mixture done\n")
