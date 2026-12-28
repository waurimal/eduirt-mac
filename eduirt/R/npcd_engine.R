# 비모수 인지진단(소규모 학급·학년용) 계산 엔진 — EduIRT npcd 분석과 책 예제(book/examples/ch22npc.R)가 함께 쓴다.
#   NPC  : 이상 응답(결합형 = DINA형, 이접형 = DINO형)과의 해밍 거리가 가장 작은 프로파일로 분류(Chiu & Douglas, 2013)
#   가중 NPC: 문항 정답률 p_j로 가중한 해밍 거리, 가중치 1 / (p_j (1 - p_j)) (Chiu & Douglas, 2013)
#   G-NPC: 결합형과 이접형 이상 응답의 가중 결합을 문항·프로파일마다 자료로 정해 반복(Chiu, Sun, & Bian, 2018)
# 모형을 추정하지 않으므로 학생 수가 적어도 쓸 수 있다. 0/1 문항만, 결측은 그 문항을 빼고 거리 계산.

.npcProfiles <- function(K, hier = NULL) {
    A <- as.matrix(expand.grid(rep(list(0:1), K)))[, K:1, drop = FALSE]
    A <- A[order(rowSums(A), apply(A, 1, paste, collapse = "")), , drop = FALSE]
    if (length(hier)) for (h in hier) A <- A[!(A[, h[2]] == 1 & A[, h[1]] == 0), , drop = FALSE]   # 선수(h1) 없이 후속(h2) 숙달 불가
    dimnames(A) <- list(apply(A, 1, paste, collapse = ""), paste0("A", seq_len(K)))
    A
}

.npcIdeal <- function(A, Q, type = c("conj", "disj")) {
    type <- match.arg(type)
    S <- A %*% t(Q)
    if (type == "conj") 1 * (sweep(S, 2, rowSums(Q), "==")) else 1 * (S > 0)
}

# 학생 × 프로파일 거리. W = 문항 가중치(길이 J), sq = TRUE면 제곱 거리(G-NPC용, 이상 응답이 0–1 사이 실수)
.npcDist <- function(Y, E, W = rep(1, ncol(Y)), sq = FALSE) {
    M <- !is.na(Y); Y0 <- Y; Y0[!M] <- 0
    D <- matrix(0, nrow(Y), nrow(E))
    for (l in seq_len(nrow(E))) {
        e <- matrix(E[l, ], nrow(Y), ncol(Y), byrow = TRUE)
        d <- if (sq) (Y0 - e)^2 else abs(Y0 - e)
        D[, l] <- rowSums(sweep(d * M, 2, W, "*"))
    }
    colnames(D) <- rownames(E); D
}

# 메인: method = "conj" | "disj" | "wconj" | "gnpc"
.npcFit <- function(Y, Q, method = "conj", hier = NULL, maxit = 100, tol = 1e-9) {
    Y <- as.matrix(Y); storage.mode(Y) <- "double"; Q <- as.matrix(Q)
    K <- ncol(Q); J <- ncol(Y)
    A <- .npcProfiles(K, hier)
    Ec <- .npcIdeal(A, Q, "conj"); Ed <- .npcIdeal(A, Q, "disj")
    p <- colMeans(Y, na.rm = TRUE)
    W <- rep(1, J); sq <- FALSE; it <- 0L; E <- Ec
    if (method == "disj") E <- Ed
    if (method == "wconj") W <- 1 / pmax(p * (1 - p), 1e-4)
    D <- .npcDist(Y, E, W, sq)
    if (method == "gnpc") {
        sq <- TRUE
        cls <- apply(D, 1, function(d) which(d == min(d))[1])   # 결합형 NPC로 시작
        for (it in seq_len(maxit)) {
            E <- Ec
            for (j in seq_len(J)) for (l in which(Ec[, j] != Ed[, j])) {   # 필요한 인지요소를 일부만 가진 프로파일
                w <- which(cls == l & !is.na(Y[, j]))
                # 그 프로파일로 분류된 학생들의 정답률 = 결합형(0)과 이접형(1) 이상 응답의 가중 결합(Chiu 외, 2018)
                E[l, j] <- if (length(w)) mean(Y[w, j]) else sum(A[l, ] * Q[j, ]) / sum(Q[j, ])   # 빈 프로파일: 가진 인지요소 비율
            }
            D <- .npcDist(Y, E, W, sq)
            new <- apply(D, 1, function(d) which(d == min(d))[1])
            if (all(new == cls)) break
            cls <- new
        }
    }
    best <- apply(D, 1, min)
    tie <- D <= best + tol
    nTie <- rowSums(tie)
    # 동점이면 사전 정보가 없으므로 동점 프로파일이 모두 같은 값을 가진 인지요소만 판정하고 나머지는 보류(NA)
    att <- t(vapply(seq_len(nrow(Y)), function(i) {
        a <- A[tie[i, ], , drop = FALSE]; v <- colMeans(a); ifelse(v == 1, 1, ifelse(v == 0, 0, NA_real_))
    }, numeric(K)))
    if (K == 1) att <- t(att)
    # 판정 여유: 인지요소 k의 판정을 뒤집는 가장 가까운 프로파일까지의 거리 − 최소 거리(해밍이면 바뀌어야 할 응답 수)
    margin <- t(vapply(seq_len(nrow(Y)), function(i) vapply(seq_len(K), function(k) {
        if (is.na(att[i, k])) return(0)
        alt <- A[, k] != att[i, k]; if (!any(alt)) return(NA_real_)
        min(D[i, alt]) - best[i] }, 0), numeric(K)))
    if (K == 1) margin <- t(margin)
    first <- apply(D, 1, function(d) which(d == min(d))[1])
    prof <- ifelse(nTie > 1, NA_character_, rownames(A)[first])
    colnames(att) <- colnames(margin) <- colnames(Q) <- paste0("A", seq_len(K))
    list(A = A, E = E, D = D, dist = best, nTie = nTie, prof = prof, first = first, att = att, margin = margin,
         method = method, iter = it, W = W, Ec = Ec)
}

# 분류된 학생으로 본 문항 특성: 이상 응답 1인 학생의 오답률(실수형), 0인 학생의 정답률(추측형), 이상 응답 일치율
.npcItems <- function(Y, f) {
    Y <- as.matrix(Y); Ei <- f$Ec[f$first, , drop = FALSE]
    t(vapply(seq_len(ncol(Y)), function(j) {
        y <- Y[, j]; e <- Ei[, j]; ok <- !is.na(y)
        c(p = mean(y, na.rm = TRUE), n1 = sum(e == 1 & ok), slip = if (any(e == 1 & ok)) mean(1 - y[e == 1 & ok]) else NA,
          n0 = sum(e == 0 & ok), guess = if (any(e == 0 & ok)) mean(y[e == 0 & ok]) else NA, agree = mean(y[ok] == e[ok]))
    }, numeric(6)))
}
