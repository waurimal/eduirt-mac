# CAT 시뮬레이션 — 자료로 문제은행 보정(mirt) 후, 구적 격자 위에서 사후분포를 갱신하며 적응형 검사를 모의 실험
irtcatClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "irtcatClass",
    inherit = irtcatBase,
    private = list(
        # 논문용 결과(APA): 본 분석(.run0) 뒤에 표·그림·결과 기술을 만든다 — R/apa.R, R/apa_build.R
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_irtcat(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,

        .init = function() {
            .apaVis(self)
            self$results$instructions$setContent(paste0('<div style="line-height:1.6">',
                '<p><b>EduIRT — CAT 시뮬레이션</b> (mirt ', utils::packageVersion("mirt"), ')</p><ul>',
                '<li>넣은 문항 응답 자료로 일차원 IRT 문제은행을 보정한 뒤, 가상 피험자에게 적응형 검사를 실시해 정확도·검사 길이·문항 노출을 봅니다.</li>',
                '<li>능력 추정은 −4 ~ 4 구적점 81개에서 N(0, 1) 사전분포로 갱신하는 EAP(또는 MAP). 결과는 난수 시드가 같으면 재현됩니다.</li>',
                '<li>문항이 많을수록(예: 50개 이상) CAT의 효율이 잘 드러납니다.</li></ul></div>'))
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
            mod <- private$.bank(X, it)
            J <- ncol(X)
            maxI <- min(o$maxItems, J); minI <- min(o$minItems, maxI)

            Q <- seq(-4, 4, length.out = 81)
            prior <- stats::dnorm(Q); prior <- prior / sum(prior)
            ei <- lapply(seq_len(J), function(j) mirt::extract.item(mod, j))
            Pq <- lapply(ei, function(e) mirt::probtrace(e, matrix(Q)))
            Iq <- vapply(ei, function(e) mirt::iteminfo(e, matrix(Q)), numeric(length(Q)))
            near <- function(th) which.min(abs(Q - th))

            cf <- try(as.matrix(mirt::coef(mod, IRTpars = TRUE, simplify = TRUE)$items), silent = TRUE)
            aPar <- if (!inherits(cf, "try-error") && "a" %in% colnames(cf)) cf[, "a"] else rep(NA, J)
            bPar <- if (!inherits(cf, "try-error")) { bc <- grep("^b[0-9]*$", colnames(cf)); if (length(bc)) rowMeans(cf[, bc, drop = FALSE]) else rep(NA, J) } else rep(NA, J)
            r$bank$addRow(rowKey = 1, values = list(name = "문항 수", value = as.character(J)))
            r$bank$addRow(rowKey = 2, values = list(name = "보정 자료", value = paste0(nrow(X), "명")))
            r$bank$addRow(rowKey = 3, values = list(name = "문항 모형", value = paste(unique(mirt::extract.mirt(mod, "itemtype")), collapse = ", ")))
            r$bank$addRow(rowKey = 4, values = list(name = "변별도 a", value = paste0("평균 ", .fmt(mean(aPar)), " (", .fmt(min(aPar)), " ~ ", .fmt(max(aPar)), ")")))
            r$bank$addRow(rowKey = 5, values = list(name = "난이도 b", value = paste0("평균 ", .fmt(mean(bPar)), " (", .fmt(min(bPar)), " ~ ", .fmt(max(bPar)), ")")))

            # ---- 가상 피험자와 응답
            set.seed(o$seed)
            N <- o$nsim
            theta <- switch(o$thetaSource,
                normal = stats::rnorm(N),
                grid = rep(seq(-3, 3, length.out = 13), length.out = N),
                estimated = { e <- mirt::fscores(mod, method = "EAP", verbose = FALSE)[, 1]; sample(e, N, replace = TRUE) })
            simResp <- function(th) {
                vapply(seq_len(J), function(j) {
                    P <- mirt::probtrace(ei[[j]], matrix(th))
                    C <- t(apply(P, 1, cumsum))
                    if (length(th) == 1) C <- matrix(C, nrow = 1)
                    as.integer(rowSums(stats::runif(length(th)) > C))
                }, integer(length(th)))
            }
            R <- simResp(theta)
            if (N == 1) R <- matrix(R, nrow = 1)

            post2est <- function(post) {
                eap <- sum(Q * post)
                list(th = if (o$estimator == "MAP") Q[which.max(post)] else eap, se = sqrt(sum((Q - eap)^2 * post)))
            }
            selectItem <- function(th, post, avail) {
                cand <- which(avail)
                if (o$select == "random") return(if (length(cand) == 1) cand else sample(cand, 1))
                if (o$select == "MI") {
                    crit <- Iq[near(th), cand]
                } else {
                    k <- near(th)
                    crit <- vapply(cand, function(j) {
                        P <- Pq[[j]]; pt <- pmax(P[k, ], 1e-12)
                        sum(post * rowSums(matrix(pt, nrow(P), ncol(P), byrow = TRUE) *
                            log(matrix(pt, nrow(P), ncol(P), byrow = TRUE) / pmax(P, 1e-12))))
                    }, 1)
                }
                top <- cand[order(-crit)][seq_len(min(o$randomesque, length(cand)))]
                if (length(top) == 1) top else sample(top, 1)
            }
            runCAT <- function(resp, trace = FALSE) {
                post <- prior; th <- o$startTheta; se <- NA
                avail <- rep(TRUE, J); used <- integer(); tr <- NULL
                for (t in seq_len(maxI)) {
                    j <- selectItem(th, post, avail)
                    avail[j] <- FALSE; used <- c(used, j)
                    post <- post * Pq[[j]][, resp[j] + 1]; post <- post / sum(post)
                    e <- post2est(post); th <- e$th; se <- e$se
                    if (trace) tr <- rbind(tr, data.frame(step = t, item = items[j], resp = resp[j], th = th, se = se))
                    if (t >= minI && o$seStop > 0 && se <= o$seStop) break
                }
                list(th = th, se = se, used = used, tr = tr)
            }
            eapItems <- function(resp, idx) {
                post <- prior
                for (j in idx) post <- post * Pq[[j]][, resp[j] + 1]
                post <- post / sum(post)
                post2est(post)
            }

            res <- lapply(seq_len(N), function(i) runCAT(R[i, ]))
            est <- vapply(res, `[[`, 1, "th"); ses <- vapply(res, `[[`, 1, "se")
            len <- vapply(res, function(x) length(x$used), 1)
            expo <- tabulate(unlist(lapply(res, `[[`, "used")), nbins = J) / N
            L <- max(1, round(mean(len)))
            fx <- lapply(seq_len(N), function(i) eapItems(R[i, ], sample(J, L)))
            fl <- lapply(seq_len(N), function(i) eapItems(R[i, ], seq_len(J)))
            fxe <- vapply(fx, `[[`, 1, "th"); fle <- vapply(fl, `[[`, 1, "th")
            stat <- function(e, s, l) list(len = l, r = stats::cor(theta, e), bias = mean(e - theta),
                rmse = sqrt(mean((e - theta)^2)), se = mean(s))
            sc <- stat(est, ses, mean(len))
            sf <- stat(fxe, vapply(fx, `[[`, 1, "se"), L)
            sa <- stat(fle, vapply(fl, `[[`, 1, "se"), J)
            rows <- list(c("평균 문항 수", sc$len, sf$len, sa$len), c("상관 r(θ, θ̂)", sc$r, sf$r, sa$r),
                c("편향", sc$bias, sf$bias, sa$bias), c("RMSE", sc$rmse, sf$rmse, sa$rmse), c("평균 SE", sc$se, sf$se, sa$se))
            for (i in seq_along(rows))
                r$summ$addRow(rowKey = i, values = list(name = rows[[i]][[1]], cat = as.numeric(rows[[i]][[2]]),
                    fixed = as.numeric(rows[[i]][[3]]), full = as.numeric(rows[[i]][[4]])))
            r$summ$setNote("r", paste0("CAT 문항 수 범위 ", min(len), " ~ ", max(len), ", 최대 노출률 ", .fmt(max(expo), 3),
                ", 한 번도 쓰이지 않은 문항 ", sum(expo == 0), "개."))
            r$summ$setNote("n", paste0("가상 피험자 ", N, "명, 선택 ", o$select, if (o$randomesque > 1) paste0(" (상위 ", o$randomesque, "개 무선)") else "",
                ", ", o$estimator, ", 최대 ", maxI, "문항", if (o$seStop > 0) paste0(" 또는 SE ≤ ", o$seStop, " (최소 ", minI, "문항)") else " 고정",
                ". 무선 고정형 = 평균 CAT 길이(", L, "문항)만큼 무선으로 고른 검사."))

            bins <- cut(theta, c(-Inf, -2, -1, 0, 1, 2, Inf),
                labels = c("−2 이하", "−2 ~ −1", "−1 ~ 0", "0 ~ 1", "1 ~ 2", "2 초과"))
            lv <- levels(bins)
            for (k in seq_along(lv)) {
                s <- bins == lv[k]
                if (!any(s)) next
                r$cond$addRow(rowKey = k, values = list(bin = lv[k], n = sum(s), len = mean(len[s]), bias = mean(est[s] - theta[s]),
                    rmse = sqrt(mean((est[s] - theta[s])^2)), se = mean(ses[s])))
            }
            ord <- order(-expo)
            for (k in seq_along(ord)) {
                j <- ord[k]
                r$expo$addRow(rowKey = k, values = list(item = items[j], rate = expo[j], a = aPar[j], b = bPar[j]))
            }
            r$expo$setNote("n", "노출률 = 그 문항을 받은 피험자 비율. 보통 .20~.25를 넘지 않게 관리(노출 제어: 상위 k개 중 무선).")

            if (o$plotExample) {
                set.seed(o$seed + 99)
                ex <- runCAT(as.vector(simResp(o$exampleTheta)), trace = TRUE)
                r$exPlot$setState(list(tr = ex$tr, true = o$exampleTheta))
            }
            if (o$plotCond) {
                cb <- cut(theta, seq(-3.5, 3.5, by = 0.5))
                d <- data.frame(theta = tapply(theta, cb, mean), rmse = tapply((est - theta)^2, cb, function(x) sqrt(mean(x))),
                    len = tapply(len, cb, mean), n = as.vector(table(cb)))
                r$condPlot$setState(list(d = d[!is.na(d$theta) & d$n >= 3, ], maxI = maxI))
            }
            if (o$plotExpo) r$expoPlot$setState(list(d = data.frame(item = items[ord], rate = expo[ord])))
        },

        .plotExample = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$tr
            d$lab <- paste0(d$item, ifelse(d$resp > 0, " +", " −"))
            p <- ggplot2::ggplot(d, ggplot2::aes(step, th)) +
                ggplot2::geom_hline(yintercept = s$true, linetype = "dashed", colour = "grey40") +
                ggplot2::geom_ribbon(ggplot2::aes(ymin = th - 1.96 * se, ymax = th + 1.96 * se), fill = "grey85") +
                ggplot2::geom_line(linewidth = 0.9) + ggplot2::geom_point(ggplot2::aes(shape = resp > 0), size = 2.4) +
                ggplot2::scale_shape_manual(values = c(`FALSE` = 1, `TRUE` = 16), labels = c(`FALSE` = "Incorrect/low", `TRUE` = "Correct/high"), name = NULL) +
                ggplot2::labs(x = "Item administered (step)", y = expression(hat(theta) ~ "± 1.96 SE"),
                    subtitle = paste0("True theta = ", s$true, " (dashed)")) + ggtheme
            print(p)
            TRUE
        },

        .plotCond = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$d
            k <- max(d$len) / max(d$rmse)
            p <- ggplot2::ggplot(d, ggplot2::aes(theta)) +
                ggplot2::geom_line(ggplot2::aes(y = rmse * k, linetype = "RMSE"), linewidth = 1) +
                ggplot2::geom_line(ggplot2::aes(y = len, linetype = "Test length"), linewidth = 0.9) +
                ggplot2::scale_y_continuous(name = "Mean test length", sec.axis = ggplot2::sec_axis(~ . / k, name = "RMSE")) +
                ggplot2::scale_linetype_manual(values = c(RMSE = "solid", `Test length` = "dashed"), name = NULL) +
                ggplot2::labs(x = expression("True" ~ theta)) + ggtheme
            print(p)
            TRUE
        },

        .plotExpo = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$d
            d$item <- factor(d$item, levels = d$item)
            # 문항이 많으면 이름이 겹치므로 몇 개 걸러 하나씩만 표시(노출률 순위 1, 1+k, …)
            J <- nrow(d); step <- max(1, ceiling(J / 25))
            brk <- levels(d$item)[seq(1, J, by = step)]
            p <- ggplot2::ggplot(d, ggplot2::aes(item, rate)) + ggplot2::geom_col(fill = "grey60", colour = "grey30") +
                ggplot2::geom_hline(yintercept = 0.25, linetype = "dashed") +
                ggplot2::scale_x_discrete(breaks = brk) +
                ggplot2::labs(x = if (step > 1) paste0("Items (sorted by exposure; every ", step, if (step == 2) "nd" else if (step == 3) "rd" else "th", " label shown)") else NULL,
                    y = "Exposure rate") + ggtheme +
                ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5, size = 7))
            print(p)
            TRUE
        }
    )
)
