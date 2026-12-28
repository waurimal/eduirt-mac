# MST(단계적 적응형 검사) 시뮬레이션 — 자료로 문제은행 보정(mirt) → 목표 θ에서 정보가 큰 문항으로 모듈 조립
# → 가상 피험자에게 모듈 단위로 라우팅하며 실시. 같은 응답으로 CAT·고정형·전체 문항과 견준다.
irtmstClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "irtmstClass",
    inherit = irtmstBase,
    private = list(
        # 논문용 결과(APA): 본 분석(.run0) 뒤에 표·그림·결과 기술을 만든다 — R/apa.R, R/apa_build.R
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_irtmst(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,

        .init = function() {
            .apaVis(self)
            self$results$instructions$setContent(paste0('<div style="line-height:1.6">',
                '<p><b>EduIRT — MST 시뮬레이션</b> (mirt ', utils::packageVersion("mirt"), ')</p><ul>',
                '<li>넣은 문항 응답 자료로 일차원 IRT 문제은행을 보정하고, 문항을 모듈로 묶어 단계적 적응형 검사(MST)를 모의 실시합니다.</li>',
                '<li>모든 학생이 라우팅 모듈을 풀고, 그 결과에 따라 다음 단계의 쉬움·보통·어려움 모듈로 갑니다.</li>',
                '<li>같은 가상 학생의 같은 응답으로 CAT, 고정형 검사, 전체 문항과 비교합니다. 난수 시드가 같으면 결과가 재현됩니다.</li></ul></div>'))
            k <- .mstStages(self$options$design)
            if (max(k) < 3) self$results$route$getColumn("m")$setVisible(FALSE)
        },

        .bank = function(X, it) {
            st <- self$results$bank$state
            key <- list(names(X), nrow(X), sum(X, na.rm = TRUE), it)
            if (!is.null(st) && identical(st$key, key)) return(st$mod)
            m <- try(suppressMessages(suppressWarnings(mirt::mirt(X, 1, itemtype = it, verbose = FALSE,
                technical = list(NCYCLES = self$options$ncycles)))), silent = TRUE)
            if (inherits(m, "try-error")) stop("문제은행을 보정하지 못했습니다: ", .irtErr(m))
            self$results$bank$setState(list(key = key, mod = m))
            m
        },

        .run0 = function() {
            o <- self$options
            r <- self$results
            items <- unlist(o$items)
            if (length(items) < 3) return()
            r$instructions$setVisible(FALSE)
            dd <- .irtX(self$data, items)
            X <- .irtApplyKey(dd$X, o$answerKey)
            it <- .irtItemtypes(X, o$itemtype, o$itemtypeSpec)$it
            J <- ncol(X)

            # ---- 설계: 단계별 모듈 수 k, 문항 수 sz, 목표 θ, 라우팅 기준
            k <- .mstStages(o$design); S <- length(k)
            L <- o$pathLen
            n1 <- if (o$routeLen > 0) o$routeLen else max(1, round(L * if (S == 2) .5 else .3))
            if (L - n1 < S - 1) stop("라우팅 모듈의 문항 수가 너무 많습니다. 한 학생이 푸는 문항 수(", L, ")보다 작아야 합니다.")
            rest <- L - n1
            sz <- c(n1, if (S == 2) rest else c(ceiling(rest / 2), floor(rest / 2)))
            need <- sum(k * sz)
            if (need > J) stop("이 설계에는 문항이 ", need, "개 필요한데 넣은 문항은 ", J, "개입니다. 한 학생이 푸는 문항 수나 모듈 수를 줄이세요.")
            tg <- list(0); cuts <- list(NULL)
            for (s in 2:S) {
                v <- .mstNums(o[[paste0("target", s)]], k[s], paste0(s, "단계 목표 θ"))
                if (is.null(v)) {
                    e <- if (S == 2) 1.2 else c(NA, 1, 1.5)[s]
                    v <- if (k[s] == 3) c(-e, 0, e) else c(-e, e) * .75
                }
                ct <- .mstNums(o[[paste0("cut", s)]], k[s] - 1, paste0(s, "단계 라우팅 기준"))
                tg[[s]] <- v
                cuts[[s]] <- if (is.null(ct)) (v[-length(v)] + v[-1]) / 2 else ct
            }

            mod <- private$.bank(X, it)
            Q <- seq(-4, 4, length.out = 81)
            prior <- stats::dnorm(Q); prior <- prior / sum(prior)
            ei <- lapply(seq_len(J), function(j) mirt::extract.item(mod, j))
            lPq <- lapply(ei, function(e) log(pmax(mirt::probtrace(e, matrix(Q)), 1e-300)))
            FQ <- seq(-4, 4, by = .001)                       # 문항 정보는 촘촘한 격자에서 읽는다
            FI <- vapply(ei, function(e) mirt::iteminfo(e, matrix(FQ)), numeric(length(FQ)))
            fidx <- function(th) pmin(pmax(round((th + 4) * 1000) + 1, 1), length(FQ))
            infoAt <- function(th) FI[fidx(th), ]

            cf <- try(as.matrix(mirt::coef(mod, IRTpars = TRUE, simplify = TRUE)$items), silent = TRUE)
            aPar <- if (!inherits(cf, "try-error") && "a" %in% colnames(cf)) cf[, "a"] else rep(NA_real_, J)
            bPar <- if (!inherits(cf, "try-error")) { bc <- grep("^b[0-9]*$", colnames(cf)); if (length(bc)) rowMeans(cf[, bc, drop = FALSE]) else rep(NA_real_, J) } else rep(NA_real_, J)
            r$bank$addRow(rowKey = 1, values = list(name = "문항 수", value = as.character(J)))
            r$bank$addRow(rowKey = 2, values = list(name = "보정 자료", value = paste0(nrow(X), "명")))
            r$bank$addRow(rowKey = 3, values = list(name = "문항 모형", value = paste(unique(mirt::extract.mirt(mod, "itemtype")), collapse = ", ")))
            r$bank$addRow(rowKey = 4, values = list(name = "변별도 a", value = paste0("평균 ", .fmt(mean(aPar)), " (", .fmt(min(aPar)), " ~ ", .fmt(max(aPar)), ")")))
            r$bank$addRow(rowKey = 5, values = list(name = "난이도 b", value = paste0("평균 ", .fmt(mean(bPar)), " (", .fmt(min(bPar)), " ~ ", .fmt(max(bPar)), ")")))

            # ---- 모듈 조립: 모듈들이 차례로 자기 목표 θ에서 정보가 가장 큰 문항을 하나씩 가져간다(겹치지 않게)
            stg <- rep(seq_len(S), k); pos <- unlist(lapply(k, seq_len)); tgv <- unlist(tg); szv <- sz[stg]
            M <- vector("list", length(stg)); left <- seq_len(J)
            tI <- lapply(tgv, infoAt)
            while (any(lengths(M) < szv)) for (m in seq_along(M)) if (length(M[[m]]) < szv[m]) {
                j <- left[which.max(tI[[m]][left])]
                M[[m]] <- c(M[[m]], j); left <- setdiff(left, j)
            }
            lab <- function(s, p) if (k[s] == 1) "라우팅" else if (k[s] == 2) c("쉬움", "어려움")[p] else c("쉬움", "보통", "어려움")[p]
            labE <- function(s, p) if (k[s] == 1) "Routing" else if (k[s] == 2) c("Easy", "Hard")[p] else c("Easy", "Medium", "Hard")[p]
            modOf <- function(s, p) which(stg == s & pos == p)

            # ---- 가상 피험자와 응답(모든 검사가 같은 응답을 쓴다)
            set.seed(o$seed)
            N <- o$nsim
            theta <- switch(o$thetaSource,
                normal = stats::rnorm(N),
                grid = rep(seq(-3, 3, length.out = 13), length.out = N),
                estimated = { e <- mirt::fscores(mod, method = "EAP", verbose = FALSE)[, 1]; sample(e, N, replace = TRUE) })
            R <- vapply(seq_len(J), function(j) {
                P <- mirt::probtrace(ei[[j]], matrix(theta))
                if (ncol(P) == 2) return(as.integer(stats::rbinom(N, 1, P[, 2])))
                C <- t(apply(P, 1, cumsum))
                as.integer(pmin(rowSums(stats::runif(N) > C), ncol(P) - 1))
            }, integer(N))

            # 로그 우도(N × 구적점)에 문항 j의 응답을 더한다
            addItem <- function(LL, who, j) { LL[who, ] <- LL[who, , drop = FALSE] + t(lPq[[j]][, R[who, j] + 1, drop = FALSE]); LL }
            LL0 <- matrix(log(prior), N, length(Q), byrow = TRUE)
            est <- function(LL) {
                W <- exp(LL - apply(LL, 1, max)); W <- W / rowSums(W)
                eap <- as.vector(W %*% Q)
                list(th = if (o$estimator == "MAP") Q[max.col(W, "first")] else eap,
                    se = sqrt(pmax(as.vector(W %*% Q^2) - eap^2, 0)))
            }
            fixedForm <- function(idx) { LL <- LL0; for (j in idx) LL <- addItem(LL, seq_len(N), j); est(LL) }
            expScore <- function(j, th) sum((seq_len(ncol(lPq[[j]])) - 1) * mirt::probtrace(ei[[j]], matrix(th))[1, ])

            # ---- MST 실시
            LL <- LL0; path <- matrix(1L, N, S); score <- numeric(N)
            for (s in seq_len(S)) {
                if (s > 1) {
                    if (o$routing == "nc") {
                        # 정답 수(합산점수) 라우팅: 지금까지 푼 문항의 기준 θ에서의 기대점수보다 높으면 위 모듈로
                        key <- apply(path[, seq_len(s - 1), drop = FALSE], 1, paste, collapse = "-"); g <- integer(N)
                        for (u in unique(key)) {
                            w <- key == u; p <- path[which(w)[1], ]
                            done <- unlist(lapply(seq_len(s - 1), function(q) M[[modOf(q, p[q])]]))
                            cs <- vapply(cuts[[s]], function(ct) sum(vapply(done, expScore, 1, th = ct)), 1)
                            g[w] <- 1L + rowSums(outer(score[w], cs, ">"))
                        }
                    } else g <- 1L + rowSums(outer(est(LL)$th, cuts[[s]], ">"))
                    path[, s] <- as.integer(g)
                }
                for (p in seq_len(k[s])) {
                    w <- which(path[, s] == p)
                    if (length(w)) for (j in M[[modOf(s, p)]]) { LL <- addItem(LL, w, j); score[w] <- score[w] + R[w, j] }
                }
            }
            eM <- est(LL)

            # ---- 비교: CAT(최대 정보, 같은 길이), 고정형(θ = 0에서 정보가 큰 문항), 전체 문항
            LL <- LL0; used <- matrix(FALSE, N, J); th <- numeric(N)
            for (t in seq_len(L)) {
                I <- FI[fidx(th), , drop = FALSE]; I[used] <- -Inf
                ch <- max.col(I, "first"); used[cbind(seq_len(N), ch)] <- TRUE
                for (j in unique(ch)) LL <- addItem(LL, which(ch == j), j)
                eC <- est(LL); th <- eC$th
            }
            eF <- fixedForm(order(-infoAt(0))[seq_len(L)])
            eA <- fixedForm(seq_len(J))
            E <- list(mst = eM, cat = eC, fixed = eF, full = eA)

            # ---- 결과 표
            for (m in seq_along(M)) {
                s <- stg[m]
                r$modules$addRow(rowKey = m, values = list(stage = s, module = lab(s, pos[m]), n = length(M[[m]]), target = tgv[m],
                    a = mean(aPar[M[[m]]]), b = mean(bPar[M[[m]]]), expo = mean(path[, s] == pos[m]),
                    items = paste(items[sort(M[[m]])], collapse = ", ")))
            }
            r$modules$setNote("n", paste0("문항 ", need, "개를 쓰고 ", J - need, "개가 남았다. 노출률은 그 모듈을 받은 가상 피험자의 비율이다."))
            r$modules$setNote("c", paste0("라우팅 기준 θ: ", paste(vapply(2:S, function(s) paste0(s, "단계 ", paste(.fmt(cuts[[s]]), collapse = ", ")), ""), collapse = "; "),
                if (o$routing == "nc") " (지금까지 푼 문항의 기대점수로 바꾸어 정답 수와 비교)" else paste0(" (", o$estimator, " 추정값과 비교)"), "."))

            nUse <- c(need, sum(colSums(used) > 0), L, J)
            nm <- c(paste0("MST ", gsub("(.)(?=.)", "\\1-", o$design, perl = TRUE)), "CAT (최대 정보)", "고정형 (θ = 0 최적)", "전체 문항")
            for (i in 1:4) {
                e <- E[[i]]
                r$summ$addRow(rowKey = i, values = list(name = nm[i], len = if (i == 4) J else L, bank = nUse[i], r = stats::cor(theta, e$th),
                    bias = mean(e$th - theta), rmse = sqrt(mean((e$th - theta)^2)), se = mean(e$se)))
            }
            r$summ$setNote("n", paste0("가상 피험자 ", N, "명, 능력 추정 ", o$estimator, ". 네 검사 모두 같은 응답 자료를 쓴다. CAT는 θ = 0에서 시작하고 노출을 제어하지 않으며, 고정형은 θ = 0에서 정보가 가장 큰 ", L, "문항이다."))

            bins <- cut(theta, c(-Inf, -2, -1, 0, 1, 2, Inf), labels = c("−2 이하", "−2 ~ −1", "−1 ~ 0", "0 ~ 1", "1 ~ 2", "2 초과"))
            RB <- vapply(E, function(e) as.vector(tapply((e$th - theta)^2, bins, function(x) sqrt(mean(x)))), numeric(6))
            nb <- as.vector(table(bins))
            for (i in which(nb > 0))
                r$cond$addRow(rowKey = i, values = list(bin = levels(bins)[i], n = nb[i], mst = RB[i, 1], cat = RB[i, 2], fixed = RB[i, 3], full = RB[i, 4]))
            r$cond$setNote("n", "참 능력 구간별 RMSE. 학생이 적은 구간의 값은 흔들림이 크다.")

            rk <- 0; hit <- numeric(S)
            for (s in 2:S) {
                tr <- 1L + rowSums(outer(theta, cuts[[s]], ">"))
                hit[s] <- mean(tr == path[, s])
                for (p in seq_len(k[s])) {
                    w <- tr == p; rk <- rk + 1
                    cnt <- tabulate(path[w, s], k[s])
                    v <- list(stage = s, true = lab(s, p), n = sum(w), e = cnt[1], h = cnt[k[s]], hit = if (sum(w)) cnt[p] / sum(w) else NA)
                    if (k[s] == 3) v$m <- cnt[2]
                    r$route$addRow(rowKey = rk, values = v)
                }
            }
            r$route$setNote("n", paste0("참 θ로 보아 가야 할 모듈로 간 비율: ", paste(vapply(2:S, function(s) paste0(s, "단계 ", .fmt(100 * hit[s], 1), "%"), ""), collapse = ", "), "."))

            pk <- apply(path, 1, paste, collapse = "")
            for (u in sort(unique(pk))) {
                w <- pk == u; p <- path[which(w)[1], ]
                r$paths$addRow(rowKey = u, values = list(path = paste(vapply(seq_len(S), function(s) lab(s, p[s]), ""), collapse = " → "), n = sum(w), pct = mean(w),
                    th = mean(theta[w]), rmse = sqrt(mean((eM$th[w] - theta[w])^2)), se = mean(eM$se[w])))
            }

            if (o$plotInfo) {
                tt <- seq(-3, 3, .05)
                d <- do.call(rbind, lapply(seq_along(M), function(m) data.frame(theta = tt, info = rowSums(FI[fidx(tt), M[[m]], drop = FALSE]),
                    module = labE(stg[m], pos[m]), stage = paste("Stage", stg[m]))))
                r$infoPlot$setState(list(d = d))
            }
            if (o$plotCond) {
                x <- c(-2.5, -1.5, -.5, .5, 1.5, 2.5)
                d <- data.frame(x = rep(x, 4), rmse = as.vector(RB), test = rep(c("MST", "CAT", "Fixed form", "All items"), each = 6))
                r$condPlot$setState(list(d = d[!is.na(d$rmse), ]))
            }
        },

        .plotInfo = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$d
            d$module <- factor(d$module, levels = intersect(c("Routing", "Easy", "Medium", "Hard"), unique(d$module)))
            p <- ggplot2::ggplot(d, ggplot2::aes(theta, info, linetype = module)) + ggplot2::geom_line(linewidth = 0.9) +
                ggplot2::facet_wrap(~stage) +
                ggplot2::scale_linetype_manual(values = c(Routing = "solid", Easy = "dashed", Medium = "solid", Hard = "dotdash"), name = NULL) +
                ggplot2::labs(x = expression(theta), y = "Module information") + ggtheme
            print(p)
            TRUE
        },

        .plotCond = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$d
            d$test <- factor(d$test, levels = c("MST", "CAT", "Fixed form", "All items"))
            p <- ggplot2::ggplot(d, ggplot2::aes(x, rmse, linetype = test, shape = test)) + ggplot2::geom_line(linewidth = 0.8) +
                ggplot2::geom_point(size = 2.4) +
                ggplot2::scale_linetype_manual(values = c("solid", "dashed", "dotdash", "dotted"), name = NULL) +
                ggplot2::scale_shape_manual(values = c(16, 1, 4, 2), name = NULL) +
                ggplot2::scale_x_continuous(breaks = c(-2.5, -1.5, -.5, .5, 1.5, 2.5), labels = c("< -2", "-2 to -1", "-1 to 0", "0 to 1", "1 to 2", "> 2")) +
                ggplot2::expand_limits(y = 0) + ggplot2::labs(x = expression("True" ~ theta), y = "RMSE") + ggtheme
            print(p)
            TRUE
        }
    )
)

# 설계 이름("133") → 단계별 모듈 수 c(1, 3, 3)
.mstStages <- function(d) as.integer(strsplit(as.character(d), "")[[1]])

# "-1.2, 0, 1.2" → 숫자 n개(오름차순). 비어 있으면 NULL
.mstNums <- function(x, n, what) {
    if (is.null(x) || !nzchar(trimws(x))) return(NULL)
    x <- gsub("[\u2212\u2013]", "-", x)
    v <- suppressWarnings(as.numeric(strsplit(trimws(x), "[,;[:space:]]+")[[1]]))
    if (anyNA(v) || length(v) != n) stop(what, "에는 숫자 ", n, "개를 쉼표로 나누어 쓰세요. 비워 두면 자동으로 정합니다.")
    if (is.unsorted(v, strictly = TRUE)) stop(what, ": 작은 값부터 차례로 쓰세요.")
    v
}
