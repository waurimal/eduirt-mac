# EduIRT 1.4.0 예제 데이터 (결측·다국면·인지진단). 실행: Rscript tools/make_data2.R  (src/eduirt 폴더에서)
library(mirt)

# 7) 결측 응답: 2PL 25문항 600명. 생략(중간 빈칸)은 능력이 낮고 문항이 어려울수록 잦고,
#    미도달(뒤쪽 연속 빈칸)은 약 20%가 18~24번 문항에서 멈춤(능력이 낮을수록 잦음)
set.seed(20261210)
J <- 25; N <- 600
a <- runif(J, 0.8, 1.9); b <- sort(rnorm(J, 0, 0.9)) * 0.6 + rnorm(J, 0, 0.5)
th <- rnorm(N)
P <- plogis(outer(th, b, "-") * matrix(a, N, J, byrow = TRUE))
X <- (matrix(runif(N * J), N, J) < P) * 1
pom <- plogis(-4.2 - 0.9 * outer(th, rep(1, J)) + 0.6 * matrix(b, N, J, byrow = TRUE))
X[matrix(runif(N * J), N, J) < pom] <- NA
stopAt <- ifelse(runif(N) < plogis(-1.6 - 0.8 * th), sample(18:24, N, TRUE), J + 1)
for (i in which(stopAt <= J)) X[i, stopAt[i]:J] <- NA
X <- as.data.frame(X); names(X) <- sprintf("item_%02d", 1:J)
write.csv(X, "data/irt_missing.csv", row.names = FALSE, na = "")
cat("missing: omitted cells (interior) / not-reached persons =", sum(stopAt <= J), "\n")

# 8) 다국면 Rasch: 학생 200명의 글 한 편을 채점자 5명 중 2명이 채점(1-2, 2-3, 3-4, 4-5, 5-1 짝 돌려 연결),
#    채점 기준 4개(content, organization, expression, mechanics) 0~3점, 평정척도형 생성
#    채점자 엄격성 R1 −0.6, R2 −0.2, R3 0, R4 0.2, R5 0.6, 기준 난이도 content 0.4, organization 0.1, expression −0.2, mechanics −0.3
#    문턱 −1.3, 0, 1.3. 편향: R5는 mechanics에서 1.5만큼 더 엄격
set.seed(20261211)
ns <- 200
sev <- c(R1 = -0.6, R2 = -0.2, R3 = 0, R4 = 0.2, R5 = 0.6)
crit <- c(content = 0.4, organization = 0.1, expression = -0.2, mechanics = -0.3)
tau <- c(-1.3, 0, 1.3)
theta <- rnorm(ns, 0.3, 1.2)
pairs <- list(c(1, 2), c(2, 3), c(3, 4), c(4, 5), c(5, 1))
rows <- list()
for (s in seq_len(ns)) {
    pr <- pairs[[(s - 1) %% 5 + 1]]
    for (r in pr) {
        sc <- sapply(seq_along(crit), function(k) {
            eta <- theta[s] - crit[k] - sev[r] - (if (r == 5 && k == 4) 1.5 else 0)
            num <- exp(c(0, cumsum(eta - tau)))
            sample(0:3, 1, prob = num / sum(num))
        })
        rows[[length(rows) + 1]] <- data.frame(student = sprintf("S%03d", s), rater = names(sev)[r],
            content = sc[1], organization = sc[2], expression = sc[3], mechanics = sc[4])
    }
}
R <- do.call(rbind, rows)
write.csv(R, "data/irt_rater.csv", row.names = FALSE)
cat("rater rows", nrow(R), "\n")

# 9) 인지진단: 분수 단원 20문항, 인지요소 4개(A1 분수 개념, A2 통분, A3 받아내림, A4 약분), 1000명(group 0·1 각 500)
#    인지요소는 다변량 정규 잠재 연속(상관 .5)을 잘라 생성(숙달률 약 .70 .55 .45 .35)
#    문항 모형: 1–8 DINA, 9–12 DINA, 13–14 A-CDM, 15–20 G-DINA(상호작용 있음)
#    DIF: group 1에서 item_09의 실수(slip)가 .10 → .35
set.seed(20261212)
Q <- rbind(diag(4), diag(4),
    c(1,1,0,0), c(1,0,1,0), c(1,0,0,1), c(0,1,1,0), c(0,1,0,1), c(0,0,1,1),
    c(1,1,0,0), c(0,1,1,0), c(1,1,1,0), c(0,1,1,1), c(1,0,1,1), c(1,1,0,1))
K <- 4; JQ <- nrow(Q); N <- 1000
Sig <- matrix(.5, K, K); diag(Sig) <- 1
Z <- MASS::mvrnorm(N, rep(0, K), Sig)
cut <- qnorm(1 - c(.70, .55, .45, .35))
A <- sweep(Z, 2, cut, ">") * 1
grp <- rep(0:1, each = N / 2)
g <- runif(JQ, .10, .22); s <- runif(JQ, .06, .15)
pcorrect <- function(j, alpha, grp1) {
    q <- which(Q[j, ] == 1); x <- alpha[q]
    gj <- g[j]; sj <- s[j]
    if (j == 9 && grp1) sj <- .35
    if (j <= 12) return(if (all(x == 1)) 1 - sj else gj)
    if (j <= 14) return(gj + (1 - sj - gj) * mean(x))              # 가산(A-CDM)
    # G-DINA: 하나만 가지면 조금, 둘 이상이면 크게 오름
    m <- sum(x); L <- length(q)
    if (m == 0) gj else if (m == L) 1 - sj else gj + (1 - sj - gj) * (m / L)^2
}
Y <- matrix(NA_integer_, N, JQ)
for (i in seq_len(N)) for (j in seq_len(JQ)) Y[i, j] <- rbinom(1, 1, pcorrect(j, A[i, ], grp[i] == 1))
D <- as.data.frame(Y); names(D) <- sprintf("item_%02d", 1:JQ)
D$group <- grp
D$true_A1 <- A[, 1]; D$true_A2 <- A[, 2]; D$true_A3 <- A[, 3]; D$true_A4 <- A[, 4]
write.csv(D, "data/cdm_math.csv", row.names = FALSE)
qtxt <- function(Qm) paste(c("# Q행렬: 한 줄 = 한 문항, 열 = 인지요소 A1~A4 (1 = 그 문항에 필요한 인지요소)", "인지요소: 분수 개념, 통분, 받아내림, 약분",
    paste0(sprintf("item_%02d", 1:JQ), ": ", apply(Qm, 1, paste, collapse = " "))), collapse = "\n")
writeLines(qtxt(Q), "data/cdm_math_Q.txt", useBytes = FALSE)
Qw <- Q; Qw[10, ] <- c(1, 1, 0, 0); Qw[18, ] <- c(0, 1, 1, 0)   # 일부러 틀린 Q행렬(item_10, item_18)
writeLines(qtxt(Qw), "data/cdm_math_Q_wrong.txt")
cat("cdm prevalence", round(colMeans(A), 2), "\n")

# 10) 다분 문항 인지진단(순차 G-DINA): 분수 단원 15문항(item_01~10 0/1, item_11~15 서술형 0~2점), 1000명(group 0·1 각 500)
#     서술형은 1단계(0→1점)와 2단계(1→2점)에 필요한 인지요소가 다름. 단계 통과는 DINA형(필요 인지요소를 다 가지면 .90/.85, 아니면 .20/.15)
#     DIF: group 1에서 item_12의 2단계(약분) 통과 확률이 .85 → .55
set.seed(20261213)
K <- 4; N <- 1000
Sig <- matrix(.5, K, K); diag(Sig) <- 1
Z <- MASS::mvrnorm(N, rep(0, K), Sig)
A <- sweep(Z, 2, qnorm(1 - c(.70, .55, .45, .35)), ">") * 1
Qd <- rbind(diag(4), diag(4), c(1, 1, 0, 0), c(0, 0, 1, 1))
steps <- list(list(c(0, 1, 0, 0), c(0, 0, 1, 0)),   # item_11: 통분 → 받아내림
              list(c(1, 0, 0, 0), c(0, 0, 0, 1)),   # item_12: 분수 개념 → 약분 (2단계 DIF)
              list(c(0, 1, 0, 0), c(0, 1, 1, 0)),   # item_13: 통분 → 통분·받아내림
              list(c(1, 1, 0, 0), c(0, 0, 1, 0)),   # item_14: 분수 개념·통분 → 받아내림
              list(c(0, 1, 1, 0), c(0, 1, 1, 0)))   # item_15: 두 단계 모두 통분·받아내림
grp <- rep(0:1, each = N / 2)
Y <- matrix(0L, N, 15)
for (j in 1:10) { q <- Qd[j, ] == 1; eta <- apply(A[, q, drop = FALSE] == 1, 1, all); Y[, j] <- rbinom(N, 1, ifelse(eta, .88, .15)) }
for (h in 1:5) {
    e1 <- apply(A[, steps[[h]][[1]] == 1, drop = FALSE] == 1, 1, all); e2 <- apply(A[, steps[[h]][[2]] == 1, drop = FALSE] == 1, 1, all)
    p2 <- ifelse(e2, .85, .15); if (h == 2) p2 <- ifelse(e2, ifelse(grp == 1, .55, .85), .15)
    x1 <- rbinom(N, 1, ifelse(e1, .90, .20)); x2 <- rbinom(N, 1, p2); Y[, 10 + h] <- x1 * (1 + x2)
}
D <- as.data.frame(Y); names(D) <- sprintf("item_%02d", 1:15)
D$group <- grp
D$true_A1 <- A[, 1]; D$true_A2 <- A[, 2]; D$true_A3 <- A[, 3]; D$true_A4 <- A[, 4]
write.csv(D, "data/cdm_poly.csv", row.names = FALSE)
ql <- c("# Q행렬(순차 모형): 0/1 문항은 한 줄, 서술형(0~2점)은 단계마다 한 줄(1단계 = 0→1점, 2단계 = 1→2점)",
    "인지요소: 분수 개념, 통분, 받아내림, 약분",
    paste0(sprintf("item_%02d", 1:10), ": ", apply(Qd, 1, paste, collapse = " ")))
for (h in 1:4) ql <- c(ql, paste0(sprintf("item_%02d", 10 + h), ": ", vapply(steps[[h]], paste, "", collapse = " "), c("   # 1단계", "   # 2단계")))
ql <- c(ql, "item_15: 0 1 1 0   # 한 줄만 쓰면 두 단계 모두 같은 인지요소")
writeLines(ql, "data/cdm_poly_Q.txt")
cat("cdm_poly score dist (item_11-15):\n"); print(sapply(D[11:15], table))
