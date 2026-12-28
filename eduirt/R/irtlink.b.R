# IRT 연계화·동등화 — NEAT(공통 문항 비동등 집단) 설계
#   동시 추정(multipleGroup, 모든 문항 모수 동일·새 집단 평균·분산 자유), 분리 추정 + 연계화 상수(MM·MS·HB·SL),
#   IRT 진점수·관찰점수 동등화(새 검사지 → 기준 검사지)
irtlinkClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "irtlinkClass",
    inherit = irtlinkBase,
    private = list(
        # 논문용 결과(APA): 본 분석(.run0) 뒤에 표·그림·결과 기술을 만든다 — R/apa.R, R/apa_build.R
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_irtlink(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,

        .init = function() {
            .apaVis(self)
            self$results$instructions$setContent(paste0('<div style="line-height:1.6">',
                '<p><b>EduIRT — IRT 연계화·동등화</b> (mirt ', utils::packageVersion("mirt"), ')</p><ul>',
                '<li>두 검사지의 응답을 한 파일에 쌓습니다: 한 행 = 학생, 열 = 두 검사지의 모든 문항(치르지 않은 문항은 빈칸), ',
                '검사지 변수(첫 수준 = 기준 검사지).</li>',
                '<li>공통 문항을 지정하면 동시 추정과 분리 추정 후 연계화(Mean/Mean, Mean/Sigma, Haebara, Stocking-Lord)를 하고, ',
                '새 검사지 원점수를 기준 검사지 원점수로 바꾸는 IRT 진점수·관찰점수 동등화표를 만듭니다(Kolen & Brennan, 2014).</li>',
                '<li>용어: 연계화(linking)는 점수·척도를 관련짓는 넓은 개념, 척도 연계화는 모수를 같은 θ 척도에 올리는 단계, 동등화(equating)는 동형 검사 점수를 서로 바꿔 쓸 수 있게 만드는 가장 엄격한 연계화.</li></ul></div>'))
        },

        .run0 = function() {
            o <- self$options
            r <- self$results
            items <- unlist(o$items)
            anchors <- intersect(unlist(o$anchors), items)
            if (length(items) < 3 || is.null(o$form) || !nzchar(o$form)) return()
            r$instructions$setVisible(FALSE)
            f0 <- self$data[[o$form]]
            dat <- self$data[!is.na(f0), , drop = FALSE]
            dd <- .irtX(dat, items)
            X <- .irtApplyKey(dd$X, o$answerKey)
            form <- droplevels(factor(dat[[o$form]][rownames(dat) %in% dd$rn]))
            if (nlevels(form) != 2) stop("검사지 변수는 두 수준이어야 합니다(첫 수준 = 기준).")
            Fn <- levels(form)
            adm <- lapply(Fn, function(f) items[vapply(X[form == f, , drop = FALSE], function(x) sum(!is.na(x)) >= 5, TRUE)])
            names(adm) <- Fn
            ref <- adm[[1]]; new <- adm[[2]]
            # 공통 문항을 비워 두면 두 검사지 모두에서 응답이 있는 문항을 공통 문항으로 쓴다
            autoAnc <- length(anchors) == 0
            if (autoAnc) anchors <- intersect(ref, new)
            if (length(anchors) < 2) stop("공통 문항이 2개 이상 필요합니다(두 검사지 모두에서 응답이 있는 문항이 ", length(anchors), "개).")
            miss <- setdiff(anchors, intersect(ref, new))
            if (length(miss) > 0) stop("공통 문항인데 한 검사지에서 응답이 없는 문항: ", paste(miss, collapse = ", "))
            it <- .irtItemtypes(X, o$itemtype, o$itemtypeSpec)$it
            tech <- list(NCYCLES = o$ncycles)
            rows <- list(c("기준 검사지", paste0(Fn[1], ": ", sum(form == Fn[1]), "명, 문항 ", length(ref), "개")),
                c("새 검사지", paste0(Fn[2], ": ", sum(form == Fn[2]), "명, 문항 ", length(new), "개")),
                c("공통 문항", paste0(length(anchors), "개 (", paste(anchors, collapse = ", "), ")",
                    if (autoAnc) " — 두 검사지 모두에서 응답이 있는 문항으로 자동 지정" else "")))
            other <- setdiff(intersect(ref, new), anchors)
            if (length(other) > 0) rows[[length(rows) + 1]] <- c("참고", paste0("두 검사지에 모두 있지만 공통 문항으로 지정하지 않은 문항: ",
                paste(other, collapse = ", "), " (표류 등으로 제외한 문항으로 보고, 동시 추정에서 두 집단의 모수를 따로 추정)"))

            # ---------- 동시 추정
            cm <- try(suppressMessages(suppressWarnings(mirt::multipleGroup(X, 1, group = form, itemtype = it,
                invariance = c(setdiff(items, other), "free_means", "free_var"), verbose = FALSE, technical = tech))), silent = TRUE)
            if (inherits(cm, "try-error")) stop("동시 추정을 하지 못했습니다: ", .irtErr(cm))
            rows[[length(rows) + 1]] <- c("동시 추정", paste0(if (length(other)) "공통 문항·고유 문항 모수를 두 집단에 같게(지정하지 않은 공통 문항은 따로)" else "모든 문항 모수를 두 집단에 같게", ", 새 집단의 평균·분산 자유 (",
                if (isTRUE(mirt::extract.mirt(cm, "converged"))) "수렴함" else "수렴하지 않음", ")"))
            for (i in seq_along(rows)) r$info$addRow(rowKey = i, values = list(name = rows[[i]][1], value = rows[[i]][2]))
            ccf <- mirt::coef(cm, simplify = TRUE)
            if (o$concurrent) {
                for (g in seq_along(Fn)) {
                    gg <- ccf[[g]]
                    r$conc$addRow(rowKey = g, values = list(form = paste0(Fn[g], if (g == 1) " (기준)" else ""),
                        mean = as.numeric(gg$means[1]), sd = sqrt(as.numeric(gg$cov[1, 1]))))
                }
                r$conc$setNote("n", "기준 집단의 능력 분포를 N(0, 1)로 두고 추정한 새 집단의 평균·표준편차(집단 능력 차이).")
                ci <- try(mirt::coef(cm, IRTpars = TRUE, simplify = TRUE)[[1]]$items, silent = TRUE)
                if (inherits(ci, "try-error")) ci <- ccf[[1]]$items
                ci <- as.matrix(ci)
                cols <- colnames(ci)[vapply(colnames(ci), function(p) !(p == "g" && all(ci[, p] == 0)) && !(p == "u" && all(ci[, p] == 1)), TRUE)]
                for (p in cols) r$pars$addColumn(name = make.names(p), title = p, type = "number")
                for (j in seq_along(items)) {
                    v <- items[j]
                    fl <- if (v %in% anchors) "공통" else if (v %in% other) paste0("둘 다 (", Fn[1], " 모수)") else if (v %in% ref) Fn[1] else Fn[2]
                    vals <- list(item = v, forms = fl)
                    for (p in cols) vals[[make.names(p)]] <- ci[j, p]
                    r$pars$addRow(rowKey = j, values = vals)
                }
            }

            # ---------- 분리 추정 + 연계화 상수
            Th <- seq(-4, 4, length.out = 81)
            w <- stats::dnorm(Th); w <- w / sum(w)
            A <- 1; B <- 0
            if (o$separate) {
                fitF <- function(f, its) {
                    m <- try(suppressMessages(suppressWarnings(mirt::mirt(X[form == f, its, drop = FALSE], 1,
                        itemtype = if (is.null(it)) NULL else it[match(its, items)], verbose = FALSE, technical = tech))), silent = TRUE)
                    if (inherits(m, "try-error")) stop("'", f, "' 분리 추정을 하지 못했습니다: ", .irtErr(m))
                    m
                }
                mR <- fitF(Fn[1], ref); mN <- fitF(Fn[2], new)
                aR <- match(anchors, ref); aN <- match(anchors, new)
                irtp <- function(m, idx) {
                    cf <- try(mirt::coef(m, IRTpars = TRUE, simplify = TRUE)$items, silent = TRUE)
                    if (inherits(cf, "try-error")) stop("분리 추정 연계화에는 IRT 모수화가 되는 문항 모형(1·2·3PL, GRM, GPCM)이 필요합니다.")
                    cf <- as.matrix(cf)[idx, , drop = FALSE]
                    bc <- grep("^b[0-9]*$", colnames(cf))
                    list(a = if ("a" %in% colnames(cf)) cf[, "a"] else rep(1, nrow(cf)), b = cf[, bc, drop = FALSE])
                }
                pR <- irtp(mR, aR); pN <- irtp(mN, aN)
                bR <- as.vector(pR$b); bN <- as.vector(pN$b)
                ok <- is.finite(bR) & is.finite(bN)
                consts <- list()
                consts$ms <- { a <- stats::sd(bR[ok]) / stats::sd(bN[ok]); c(a, mean(bR[ok]) - a * mean(bN[ok])) }
                consts$mm <- { a <- mean(pN$a) / mean(pR$a); c(a, mean(bR[ok]) - a * mean(bN[ok])) }
                eiR <- lapply(aR, function(j) mirt::extract.item(mR, j))
                eiN <- lapply(aN, function(j) mirt::extract.item(mN, j))
                PR <- lapply(eiR, function(e) mirt::probtrace(e, matrix(Th)))
                ER <- Reduce(`+`, lapply(eiR, function(e) mirt::expected.item(e, matrix(Th), min = 0)))
                hb <- function(p) {
                    if (p[1] <= 0) return(1e10)
                    tt <- matrix((Th - p[2]) / p[1])
                    sum(vapply(seq_along(eiN), function(k) sum(w * rowSums((PR[[k]] - mirt::probtrace(eiN[[k]], tt))^2)), 1))
                }
                sl <- function(p) {
                    if (p[1] <= 0) return(1e10)
                    tt <- matrix((Th - p[2]) / p[1])
                    EN <- Reduce(`+`, lapply(eiN, function(e) mirt::expected.item(e, tt, min = 0)))
                    sum(w * (ER - EN)^2)
                }
                consts$hb <- stats::optim(consts$ms, hb)$par
                consts$sl <- stats::optim(consts$ms, sl)$par
                labs <- c(mm = "Mean/Mean", ms = "Mean/Sigma", hb = "Haebara", sl = "Stocking-Lord")
                k <- 0
                for (mth in o$linkMethods) {
                    k <- k + 1
                    r$consts$addRow(rowKey = k, values = list(method = labs[[mth]], A = consts[[mth]][1], B = consts[[mth]][2]))
                }
                r$consts$setNote("n", paste0("새 검사지 척도의 θ를 기준 척도로: θ* = Aθ + B, a* = a/A, b* = Ab + B. ",
                    "Haebara·Stocking-Lord는 θ ~ N(0, 1) 가중(−4 ~ 4, 81점)으로 최소화. 다분 문항은 b = 범주 경계 전체."))
                A <- consts$sl[1]; B <- consts$sl[2]
                for (i in seq_along(anchors)) {
                    r$anch$addRow(rowKey = i, values = list(item = anchors[i], a_ref = pR$a[i], b_ref = mean(pR$b[i, ]),
                        a_new = pN$a[i], b_new = mean(pN$b[i, ]), a_sl = pN$a[i] / A, b_sl = A * mean(pN$b[i, ]) + B))
                }
                r$anch$setNote("n", "다분 문항의 b는 범주 경계의 평균. 연계화가 잘 되면 '기준'과 '새 → 기준' 값이 비슷함(크게 어긋나는 문항은 공통 문항 DIF를 의심).")
            }

            # ---------- 동등화 (동시 추정 모수: 모든 문항이 기준 척도 위에 있음)
            mg1 <- mirt::extract.group(cm, 1)
            eAll <- lapply(seq_along(items), function(j) mirt::extract.item(mg1, j))
            # 공통 문항으로 지정하지 않은 문항은 집단마다 모수가 다르므로 새 검사지 쪽은 새 집단(2)의 모수를 쓴다
            mg2 <- mirt::extract.group(cm, 2)
            eNew <- lapply(seq_along(items), function(j) if (items[j] %in% other) mirt::extract.item(mg2, j) else eAll[[j]])
            tccE <- function(th, its, E) Reduce(`+`, lapply(match(its, items), function(j) mirt::expected.item(E[[j]], matrix(th), min = 0)))
            tcc <- function(th, its) tccE(th, its, if (identical(its, new)) eNew else eAll)
            lowR <- tcc(-30, ref); lowN <- tcc(-30, new)
            maxN <- sum(vapply(new, function(v) max(X[[v]], na.rm = TRUE) - min(X[[v]], na.rm = TRUE), 1))
            maxR <- sum(vapply(ref, function(v) max(X[[v]], na.rm = TRUE) - min(X[[v]], na.rm = TRUE), 1))
            xs <- 0:maxN
            eq <- data.frame(x = xs, theta = NA_real_, y = NA_real_, fx = NA_real_, yo = NA_real_)

            # 진점수: τ_new(θ) = x 인 θ → τ_ref(θ). 정의역 밖(추측도 아래·만점)은 Kolen & Brennan 선형 외삽
            if (o$trueScore || o$plotEq) {
                for (i in seq_along(xs)) {
                    if (xs[i] <= lowN || xs[i] >= maxN) next
                    u <- try(stats::uniroot(function(t) tcc(t, new) - xs[i], c(-15, 15))$root, silent = TRUE)
                    if (!inherits(u, "try-error")) { eq$theta[i] <- u; eq$y[i] <- tcc(u, ref) }
                }
                lo <- xs <= lowN
                eq$y[lo] <- xs[lo] * lowR / lowN
                eq$y[xs == maxN] <- maxR
                if (lowN <= 0) eq$y[xs == 0] <- 0
            }

            # 관찰점수: 합성 집단 θ 분포 위에서 Lord–Wingersky 재귀로 원점수 분포 → 동백분위 동등화
            if (o$obsScore) {
                Q <- seq(-6, 6, length.out = 121)
                gp <- lapply(seq_along(Fn), function(g) { x <- ccf[[g]]; c(m = as.numeric(x$means[1]), s = sqrt(as.numeric(x$cov[1, 1]))) })
                wN <- o$synW
                q <- (1 - wN) * stats::dnorm(Q, gp[[1]]["m"], gp[[1]]["s"]) + wN * stats::dnorm(Q, gp[[2]]["m"], gp[[2]]["s"])
                q <- q / sum(q)
                lw <- function(its, E = eAll) {
                    f <- matrix(1, length(Q), 1)
                    for (j in match(its, items)) {
                        P <- mirt::probtrace(E[[j]], matrix(Q))
                        K <- ncol(P)
                        g <- matrix(0, length(Q), ncol(f) + K - 1)
                        for (k in seq_len(K)) g[, k:(k + ncol(f) - 1)] <- g[, k:(k + ncol(f) - 1)] + f * P[, k]
                        f <- g
                    }
                    as.vector(colSums(f * q))
                }
                fX <- lw(new, eNew); fY <- lw(ref)
                FX <- cumsum(fX); FY <- cumsum(fY)
                prX <- c(0, FX[-length(FX)]) + fX / 2                      # 백분위 순위/100 (연속화)
                inv <- function(p) {                                       # Kolen & Brennan (2014) 식 2.18
                    yu <- which(FY > p)[1]
                    if (is.na(yu)) return(length(FY) - 0.5)
                    Fb <- if (yu > 1) FY[yu - 1] else 0
                    (p - Fb) / fY[yu] + (yu - 1) - 0.5
                }
                eq$fx <- fX
                eq$yo <- vapply(prX, inv, 1)
                mom <- function(f) {
                    s <- seq_along(f) - 1; m <- sum(s * f); v <- sum((s - m)^2 * f)
                    c(m, sqrt(v), sum((s - m)^3 * f) / v^1.5, sum((s - m)^4 * f) / v^2)
                }
                if (o$scoreDist) {
                    fYX <- tapply(fX, round(eq$yo, 6), sum)
                    yv <- as.numeric(names(fYX))
                    mm <- sum(yv * fYX); vv <- sum((yv - mm)^2 * fYX)
                    rows <- list(list(paste0(Fn[2], " (새) 원점수"), mom(fX)), list(paste0(Fn[1], " (기준) 원점수"), mom(fY)),
                        list("새 → 기준 관찰점수 등가", c(mm, sqrt(vv), sum((yv - mm)^3 * fYX) / vv^1.5, sum((yv - mm)^4 * fYX) / vv^2)))
                    for (i in seq_along(rows))
                        r$dist$addRow(rowKey = i, values = list(score = rows[[i]][[1]], mean = rows[[i]][[2]][1],
                            sd = rows[[i]][[2]][2], skew = rows[[i]][[2]][3], kurt = rows[[i]][[2]][4]))
                    r$dist$setNote("n", "동등화가 잘 되면 '새 → 기준 등가'의 평균·SD·왜도·첨도가 기준 검사지 원점수와 거의 같음.")
                }
            }

            if (o$trueScore || o$obsScore) {
                for (i in seq_len(nrow(eq))) {
                    v <- list(x = eq$x[i])
                    if (o$trueScore) { v$theta <- if (is.na(eq$theta[i])) "" else eq$theta[i]; v$y <- eq$y[i] }   # θ가 정의되지 않는 점수는 빈칸
                    if (o$obsScore) { v$fx <- eq$fx[i]; v$yo <- eq$yo[i] }
                    r$eqtab$addRow(rowKey = i, values = v)
                }
                nt <- character()
                if (o$trueScore) nt <- c(nt, paste0("진점수 동등화: 새 검사지 진점수 x의 θ를 구해 그 θ에서 기준 검사지 진점수를 계산. ",
                    "추측도 때문에 진점수가 정의되지 않는 ", floor(lowN), "점 이하는 (0, 0)–(추측도 합) 선형 외삽, 만점은 만점으로(θ 빈칸)."))
                if (o$obsScore) nt <- c(nt, paste0("관찰점수 동등화: 합성 집단(새 검사지 집단 ", round(100 * o$synW), "%, 기준 집단 ",
                    round(100 * (1 - o$synW)), "%)의 θ 분포에서 Lord–Wingersky 재귀로 두 검사지 원점수 분포를 만든 뒤 동백분위 동등화(연속화)."))
                r$eqtab$setNote("n", paste(nt, collapse = " "))
                r$eqtab$setNote("r", "모든 문항 모수는 동시 추정(기준 척도)의 값을 쓴다(Kolen & Brennan, 2014, 6장).")
            }
            if (o$plotTcc)
                r$tccPlot$setState(list(d = rbind(data.frame(theta = Th, y = tcc(Th, ref), form = paste0(Fn[1], " (reference)")),
                    data.frame(theta = Th, y = tcc(Th, new), form = paste0(Fn[2], " (new)")))))
            if (o$plotEq) {
                d <- NULL
                if (o$trueScore || !o$obsScore) d <- rbind(d, data.frame(x = eq$x, y = eq$y, method = "IRT true score"))
                if (o$obsScore) d <- rbind(d, data.frame(x = eq$x, y = eq$yo, method = "IRT observed score"))
                r$eqPlot$setState(list(d = d[!is.na(d$y), ], maxN = maxN, maxR = maxR, Fn = Fn))
            }
        },

        .plotTcc = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            p <- ggplot2::ggplot(s$d, ggplot2::aes(theta, y, linetype = form)) + ggplot2::geom_line(linewidth = 1) +
                ggplot2::labs(x = expression(theta ~ "(reference scale)"), y = "Expected total score", linetype = NULL) + ggtheme
            print(p)
            TRUE
        },

        .plotEq = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            p <- ggplot2::ggplot(s$d, ggplot2::aes(x, y, linetype = method, shape = method)) +
                ggplot2::geom_abline(slope = s$maxR / s$maxN, intercept = 0, linetype = "dotted", colour = "grey50") +
                ggplot2::geom_line(linewidth = 0.9) + ggplot2::geom_point(size = 1.4) +
                ggplot2::scale_shape_manual(values = c(16, 1), name = NULL) + ggplot2::scale_linetype_manual(values = c("solid", "dashed"), name = NULL) +
                ggplot2::labs(x = paste0("Score on ", s$Fn[2], " (new)"), y = paste0("Equivalent score on ", s$Fn[1], " (reference)"),
                    subtitle = "Dotted: proportional (same percent correct)") + ggtheme
            print(p)
            TRUE
        }
    )
)
