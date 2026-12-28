# 다국면 Rasch 모형 — TAM::tam.mml.mfr. 한 행 = 피험자 × 국면 조합(예: 학생 × 채점자), 열 = 채점 기준 점수
# 내부에서 국면 이름은 F1, F2 …, 수준은 L1, L2 …, 채점 기준은 I1, I2 …로 바꿔 추정하고 표시할 때 되돌린다.
irtmfrmClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "irtmfrmClass",
    inherit = irtmfrmBase,
    private = list(
        # 논문용 결과(APA): 본 분석(.run0) 뒤에 표·그림·결과 기술을 만든다 — R/apa.R, R/apa_build.R
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_irtmfrm(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,

        .init = function() {
            .apaVis(self)
            self$results$instructions$setContent(paste0('<div style="line-height:1.6">',
                '<p><b>EduIRT — 다국면 Rasch 모형</b> (TAM ', utils::packageVersion("TAM"), ')</p><ul>',
                '<li>자료 형식: <b>한 행 = 피험자 한 명을 채점자 한 명이 채점한 결과</b>. 열은 피험자 ID, 채점자(국면), 채점 기준별 점수.</li>',
                '<li>log(P<sub>k</sub>/P<sub>k−1</sub>) = θ<sub>n</sub> − δ<sub>i</sub> − ρ<sub>j</sub> − τ<sub>k</sub> (Linacre, 1989). ',
                'δ = 채점 기준 난이도, ρ = 채점자 엄격성(양수일수록 엄격), τ = 평정 척도 문턱.</li>',
                '<li>국면은 여러 개 넣을 수 있습니다(예: 채점자, 과제). 국면 측정값은 평균 0으로 맞춥니다(마지막 수준 = 나머지 합의 음수).</li>',
                '<li>모든 채점자가 모든 학생을 채점할 필요는 없지만, 채점 설계가 서로 <b>연결</b>되어 있어야 같은 척도로 비교할 수 있습니다.</li></ul></div>'))
            o <- self$options
            for (k in seq_along(o$facets)) self$results$facetTabs$addItem(key = o$facets[[k]])
            if (o$facetFit) self$results$facetTabs$addItem(key = "채점 기준")
        },

        .prep = function() {
            o <- self$options
            d <- self$data
            items <- unlist(o$items); facs <- unlist(o$facets)
            keep <- !is.na(d[[o$person]]) & stats::complete.cases(d[, facs, drop = FALSE])
            S <- .numdf(d[, items, drop = FALSE])
            keep <- keep & rowSums(!is.na(S)) > 0
            d <- d[keep, , drop = FALSE]; S <- S[keep, , drop = FALSE]
            S <- as.data.frame(lapply(S, function(v) v - min(v, na.rm = TRUE)))
            names(S) <- paste0("I", seq_along(items))
            levs <- list(); F <- data.frame(row.names = seq_len(nrow(d)))
            for (k in seq_along(facs)) {
                x <- as.character(d[[facs[k]]])
                lv <- unique(x); lv <- lv[order(suppressWarnings(as.numeric(lv)), lv)]
                levs[[k]] <- lv
                F[[paste0("F", k)]] <- factor(paste0("L", match(x, lv)), levels = paste0("L", seq_along(lv)))
            }
            list(S = S, F = F, pid = as.character(d[[o$person]]), rn = rownames(d), items = items, facs = facs, levs = levs)
        },

        # 내부 모수 이름 → 보기 좋은 이름
        .lab = function(nm, P) {
            parts <- strsplit(nm, ":", fixed = TRUE)[[1]]
            vapply(parts, function(p) {
                if (grepl("^I[0-9]+$", p)) return(P$items[as.integer(sub("I", "", p))])
                if (grepl("^step[0-9]+$", p)) return(sub("step", "τ", p))
                m <- regmatches(p, regexec("^F([0-9]+)L([0-9]+)$", p))[[1]]
                if (length(m) == 3) { k <- as.integer(m[2]); return(P$levs[[k]][as.integer(m[3])]) }
                p
            }, "")
        },

        .facetName = function(f, P) {
            parts <- strsplit(f, ":", fixed = TRUE)[[1]]
            paste(vapply(parts, function(p) if (p == "item") "채점 기준" else if (p == "step") "척도"
                else if (grepl("^F[0-9]+$", p)) P$facs[as.integer(sub("F", "", p))] else p, ""), collapse = " × ")
        },

        # 주의: .formula는 jmvcore가 syntax 모드 출력에 쓰는 예약 이름이라 쓰지 않는다
        .mfrFormula = function(P, inter = NULL) {
            o <- self$options
            fs <- names(P$F)
            st <- switch(o$stepType, rsm = "step", item = "item:step", facet = paste0(fs[1], ":step"))
            terms <- c("item", fs, "step", if (o$stepType != "rsm") st, inter)
            stats::as.formula(paste("~", paste(unique(terms), collapse = " + ")))
        },

        .fitMfr = function(P, fml) {
            m <- try(suppressMessages(suppressWarnings(utils::capture.output(mm <- TAM::tam.mml.mfr(P$S, facets = P$F,
                formulaA = fml, pid = P$pid, verbose = FALSE, control = list(maxiter = self$options$ncycles))))), silent = TRUE)
            if (inherits(m, "try-error")) stop("다국면 모형을 추정하지 못했습니다: ", .irtErr(m))
            mm
        },

        .run0 = function() {
            o <- self$options
            r <- self$results
            if (is.null(o$person) || length(o$facets) == 0 || length(o$items) == 0) return()
            r$instructions$setVisible(FALSE)
            P <- private$.prep()
            fs <- names(P$F)
            inter <- switch(o$inter, none = NULL, itemFacet = paste0("item:", fs[1]),
                facetFacet = if (length(fs) >= 2) paste0(fs[1], ":", fs[2]) else stop("첫 국면 × 둘째 국면 상호작용에는 국면이 두 개 필요합니다."))
            m0 <- private$.fitMfr(P, private$.mfrFormula(P))
            m <- if (is.null(inter)) m0 else private$.fitMfr(P, private$.mfrFormula(P, inter))
            xf <- m$xsi.facets
            K <- max(as.matrix(P$S), na.rm = TRUE)

            # ---- 모형 정보
            conn <- private$.connected(P)
            rows <- list(c("자료", paste0("관찰 행 ", nrow(P$S), "개, 피험자 ", length(unique(P$pid)), "명, 채점 기준 ", ncol(P$S),
                    "개, 점수 0~", K, "(최솟값을 0으로 맞춤)")),
                c("국면", paste(vapply(seq_along(fs), function(k) paste0(P$facs[k], " ", length(P$levs[[k]]), "수준"), ""), collapse = ", ")),
                c("모형", paste0(switch(o$stepType, rsm = "평정척도형(공통 척도)", item = "부분점수형(채점 기준별 척도)",
                    facet = paste0(P$facs[1], "별 척도")), if (!is.null(inter)) paste0(" + 상호작용 ", private$.facetName(inter, P)) else "")),
                c("적합", paste0("로그우도 = ", .fmt(m$ic$loglike), ", AIC = ", .fmt(m$ic$AIC), ", BIC = ", .fmt(m$ic$BIC), ", 모수 ", m$ic$Npars, "개")),
                c("연결성", if (conn) "채점 설계가 하나로 연결되어 있음" else "연결되지 않은 부분 집합이 있음 — 부분 집합 사이의 측정값은 비교할 수 없습니다"))
            for (i in seq_along(rows)) r$info$addRow(rowKey = i, values = list(name = rows[[i]][1], value = rows[[i]][2]))

            # ---- 피험자 측정값(WLE)
            w <- suppressMessages(suppressWarnings(TAM::tam.wle(m, progress = FALSE)))
            thp <- stats::setNames(w$theta, w$pid); sep <- stats::setNames(w$error, w$pid)
            thbar <- mean(w$theta[is.finite(w$theta)])

            # ---- 국면별 측정값
            # tam.fit은 난수(모의 잔차)를 쓰므로 시드를 고정해 실행마다 같은 값이 나오게 한다(2026-12-15).
            # 사용자의 난수 상태는 계산 뒤 되돌린다.
            .oldSeed <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) get(".Random.seed", envir = globalenv()) else NULL
            set.seed(1212)
            fit <- try(suppressMessages(suppressWarnings(TAM::tam.fit(m, progress = FALSE)$itemfit)), silent = TRUE)
            if (is.null(.oldSeed)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", .oldSeed, envir = globalenv())
            if (inherits(fit, "try-error")) fit <- NULL
            groups <- c(stats::setNames(fs, P$facs), `채점 기준` = "item")
            for (g in names(groups)) {
                if (!o$facetFit) break
                fac <- groups[[g]]
                tb <- r$facetTabs$get(key = g)
                xs <- xf[xf$facet == fac, , drop = FALSE]
                for (i in seq_len(nrow(xs))) {
                    pn <- xs$parameter[i]
                    if (fac == "item") { j <- as.integer(sub("I", "", pn)); obsv <- P$S[[j]]; el <- P$items[j] }
                    else { lv <- sub(paste0("^", fac), "", pn); sel <- P$F[[fac]] == lv
                        obsv <- unlist(P$S[sel, , drop = FALSE]); el <- private$.lab(pn, P) }
                    fr <- if (!is.null(fit)) fit[fit$parameter == pn, , drop = FALSE] else NULL
                    has <- !is.null(fr) && nrow(fr) == 1
                    tb$addRow(rowKey = i, values = list(el = el, n = sum(!is.na(obsv)), obs = mean(obsv, na.rm = TRUE),
                        fair = private$.fairElement(m, fac, pn, thbar), m = xs$xsi[i], se = xs$se.xsi[i],
                        infit = if (has) fr$Infit else NA, inz = if (has) fr$Infit_t else NA,
                        outfit = if (has) fr$Outfit else NA, outz = if (has) fr$Outfit_t else NA))
                }
                tb$setNote("n", paste0(if (fac == "item") "측정값이 클수록 어려운 채점 기준. " else "측정값이 클수록 엄격(같은 수행에 낮은 점수). ",
                    "공정 평균 = 다른 국면을 평균 수준으로 두고 평균 능력의 피험자가 받을 기대 점수(원점수 척도, Linacre). ",
                    "infit·outfit MSQ 0.5~1.5 양호; 1.5보다 크면 일관성 없는 채점(잡음), 0.5보다 작으면 중앙 집중·후광 등 지나치게 예측 가능한 채점 의심."))
            }

            # ---- 척도 문턱
            st <- private$.steps(m, P, K)
            for (i in seq_len(nrow(st))) r$steps$addRow(rowKey = i, values = list(scale = st$scale[i], step = st$step[i],
                est = st$est[i], se = st$se[i]))
            r$steps$setNote("n", "인접 두 점수의 확률이 같아지는 지점(로짓). 문턱이 차례로 커지지 않으면 그 점수 범주가 거의 쓰이지 않은 것 — 채점 기준표 점검.")
            r$catPlot$setState(list(st = st, K = K))

            # ---- 분리 지수
            if (o$sepTab) {
                k <- 0
                for (g in names(groups)) {
                    xs <- xf[xf$facet == groups[[g]], , drop = FALSE]
                    k <- k + 1
                    private$.sepRow(r$sep, k, g, xs$xsi, xs$se.xsi)
                }
                private$.sepRow(r$sep, k + 1, "피험자", w$theta, w$error, chi = FALSE)
                r$sep$setNote("n", paste0("분리 신뢰도 = 참 분산 / 관찰 분산. 채점자 국면에서는 값이 클수록 채점자 간 엄격성 차이가 뚜렷하다는 뜻(바람직하지 않음: 채점자가 서로 바꿔 쓸 수 없음). ",
                    "고정 χ²: 모든 요소의 측정값이 같다는 가설 검정(유의하면 엄격성·난이도가 서로 다름). 층 수 = (4G + 1)/3."))
            }

            # ---- 피험자 요약
            if (o$personTab) {
                ok <- is.finite(w$theta)
                vals <- list(c("피험자 수", length(w$theta)), c("평균 (로짓)", mean(w$theta[ok])), c("SD", stats::sd(w$theta[ok])),
                    c("평균 SE", sqrt(mean(w$error[ok]^2))), c("WLE 신뢰도", .irtNum(attr(w, "WLE.rel") %||% w$WLE.rel[1])),
                    c("EAP 신뢰도", .irtNum(m$EAP.rel)))
                for (i in seq_along(vals)) r$persons$addRow(rowKey = i, values = list(name = vals[[i]][1], value = as.numeric(vals[[i]][2])))
            }

            # ---- 상호작용
            if (!is.null(inter)) {
                bs <- xf[xf$facet == inter, , drop = FALSE]
                parts <- strsplit(inter, ":", fixed = TRUE)[[1]]
                r$bias$getColumn("a")$setTitle(private$.facetName(parts[1], P))
                r$bias$getColumn("b")$setTitle(private$.facetName(parts[2], P))
                bd <- data.frame(a = character(), b = character(), est = numeric(), se = numeric())
                for (i in seq_len(nrow(bs))) {
                    lb <- private$.lab(bs$parameter[i], P)
                    t <- bs$xsi[i] / bs$se.xsi[i]
                    r$bias$addRow(rowKey = i, values = list(a = lb[1], b = lb[2], est = bs$xsi[i], se = bs$se.xsi[i], t = t,
                        flag = if (is.finite(t) && abs(t) >= o$interN) (if (t > 0) "더 엄격" else "더 관대") else ""))
                    bd[i, ] <- list(lb[1], lb[2], bs$xsi[i], bs$se.xsi[i])
                }
                r$bias$setNote("n", paste0("편향 = 주효과로 설명되지 않는 이 조합만의 차이(로짓). 양수 = 이 조합에서 예상보다 낮은 점수(더 엄격). |t| ≥ ",
                    o$interN, "이면 표시. 상호작용 항은 각 요소 안에서 합이 0이 되도록 제약."))
                r$biasPlot$setState(list(d = bd, a = private$.facetName(parts[1], P), b = private$.facetName(parts[2], P)))
                x2 <- 2 * (m$ic$loglike - m0$ic$loglike); df <- m$ic$Npars - m0$ic$Npars
                r$comp$addRow(rowKey = 1, values = list(model = "주효과", npar = m0$ic$Npars, ll = m0$ic$loglike, aic = m0$ic$AIC, bic = m0$ic$BIC))
                r$comp$addRow(rowKey = 2, values = list(model = "주효과 + 상호작용", npar = m$ic$Npars, ll = m$ic$loglike, aic = m$ic$AIC,
                    bic = m$ic$BIC, x2 = x2, df = df, p = stats::pchisq(x2, df, lower.tail = FALSE)))
            } else {
                r$bias$setVisible(FALSE); r$comp$setVisible(FALSE); r$biasPlot$setVisible(FALSE)
            }

            # ---- Wright map
            if (o$plotWright) {
                d <- do.call(rbind, lapply(names(groups), function(g) {
                    xs <- xf[xf$facet == groups[[g]], , drop = FALSE]
                    data.frame(facet = g, lab = vapply(xs$parameter, function(p) private$.lab(p, P)[1], ""), m = xs$xsi)
                }))
                r$wright$setState(list(theta = w$theta[is.finite(w$theta)], d = d))
            }

            # ---- 저장
            if (isTRUE(o$thetaOut) && r$thetaOut$isNotFilled()) {
                r$thetaOut$setRowNums(P$rn)
                r$thetaOut$setValues(as.numeric(thp[P$pid]))
            }
            if (isTRUE(o$fairOut) && r$fairOut$isNotFilled()) {
                fa <- private$.fairPersons(m, thp)
                r$fairOut$setRowNums(P$rn)
                r$fairOut$setValues(as.numeric(fa[P$pid]))
            }
        },

        # 모수 열 → 국면 구성(예: "item", "F1", "item:F1", "step", "item:step")
        .colFacets = function(m) {
            xf <- m$xsi.facets
            cn <- dimnames(m$A)[[3]]
            f <- xf$facet[match(cn, xf$parameter)]
            f[is.na(f)] <- ""
            lapply(strsplit(f, ":", fixed = TRUE), function(x) x)
        },

        # 범주 기대 점수: A 행 하나, 쓸 열(logical), θ
        .expScore = function(m, row, use, theta) {
            A <- m$A[row, , , drop = TRUE]
            xsi <- m$xsi$xsi
            K <- nrow(A) - 1
            vapply(theta, function(t) {
                eta <- (0:K) * t + as.vector(A[, use, drop = FALSE] %*% xsi[use])   # TAM: η = Bθ + Aξ (A에 부호 포함)
                p <- exp(eta - max(eta)); p <- p / sum(p)
                sum((0:K) * p)
            }, 1)
        },

        # 요소 하나의 공정 평균: 그 요소의 국면과 척도 모수만 남기고 θ = 피험자 평균
        .fairElement = function(m, fac, pn, thbar) {
            cf <- private$.colFacets(m)
            use <- vapply(cf, function(x) length(x) > 0 && all(x %in% c(fac, "step")), TRUE)
            rn <- dimnames(m$A)[[1]]
            if (fac == "item") rows <- which(startsWith(rn, paste0(pn, "-")))
            else rows <- which(grepl(paste0("(^|-)", pn, "(-|$)"), rn))
            if (length(rows) == 0) return(NA)
            # 채점 기준이 여럿이면 기준마다 다른 척도(item:step)를 평균
            mean(vapply(rows, function(rw) private$.expScore(m, rw, use, thbar), 1))
        },

        # 피험자 공정 평균: 채점 기준·척도 모수만 남기고(국면 = 평균) 채점 기준별 기대 점수의 평균
        .fairPersons = function(m, thp) {
            cf <- private$.colFacets(m)
            use <- vapply(cf, function(x) length(x) > 0 && all(x %in% c("item", "step")), TRUE)
            rn <- dimnames(m$A)[[1]]
            J <- length(unique(sub("-.*$", "", rn)))
            rows <- vapply(seq_len(J), function(j) which(startsWith(rn, paste0("I", j, "-")))[1], 1L)
            ev <- sapply(rows, function(rw) private$.expScore(m, rw, use, as.numeric(thp)))
            ev <- matrix(ev, nrow = length(thp))
            stats::setNames(rowMeans(ev), names(thp))
        },

        .steps = function(m, P, K) {
            xf <- m$xsi.facets
            base <- xf[xf$facet == "step", , drop = FALSE]
            tau <- stats::setNames(base$xsi, base$parameter)
            o <- self$options
            if (o$stepType == "rsm")
                return(data.frame(scale = "공통", step = paste0("τ", seq_along(tau)), est = base$xsi, se = base$se.xsi))
            f2 <- if (o$stepType == "item") "item:step" else paste0("step:", names(P$F)[1])
            if (!(f2 %in% xf$facet)) f2 <- if (o$stepType == "item") "step:item" else paste0(names(P$F)[1], ":step")
            xs <- xf[xf$facet == f2, , drop = FALSE]
            out <- list()
            for (i in seq_len(nrow(xs))) {
                pr <- strsplit(xs$parameter[i], ":", fixed = TRUE)[[1]]
                sp <- pr[grepl("^step", pr)]; el <- pr[!grepl("^step", pr)]
                out[[i]] <- data.frame(scale = private$.lab(el, P)[1], step = sub("step", "τ", sp),
                    est = tau[sp] + xs$xsi[i], se = NA_real_)
            }
            d <- do.call(rbind, out)
            d[order(d$scale, d$step), ]
        },

        .sepRow = function(tb, key, name, est, se, chi = TRUE) {
            ok <- is.finite(est) & is.finite(se)
            est <- est[ok]; se <- se[ok]
            sdo <- stats::sd(est); rmse <- sqrt(mean(se^2))
            tv <- max(sdo^2 - rmse^2, 0); g <- sqrt(tv) / rmse
            v <- list(facet = name, sd = sdo, rmse = rmse, g = g, strata = (4 * g + 1) / 3, rel = tv / sdo^2)
            if (chi) {
                wt <- 1 / se^2; mw <- sum(wt * est) / sum(wt)
                x2 <- sum(wt * (est - mw)^2)
                v$x2 <- x2; v$df <- length(est) - 1; v$p <- stats::pchisq(x2, length(est) - 1, lower.tail = FALSE)
            }
            tb$addRow(rowKey = key, values = v)
        },

        # 피험자–국면 연결성: 피험자와 모든 국면 수준을 마디로 한 그래프가 하나로 이어져 있는가
        .connected = function(P) {
            nodes <- c(paste0("p:", unique(P$pid)))
            for (k in seq_along(P$F)) nodes <- c(nodes, paste0("f", k, ":", levels(P$F[[k]])))
            parent <- stats::setNames(seq_along(nodes), nodes)
            find <- function(x) { while (parent[x] != x) x <- parent[x]; x }
            for (i in seq_len(nrow(P$F))) {
                a <- find(match(paste0("p:", P$pid[i]), nodes))
                for (k in seq_along(P$F)) {
                    b <- find(match(paste0("f", k, ":", P$F[[k]][i]), nodes))
                    if (a != b) parent[b] <- a
                }
            }
            roots <- vapply(seq_along(nodes), find, 1)
            length(unique(roots)) == 1
        },

        .plotWright = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$d
            d$facet <- factor(d$facet, levels = unique(d$facet))
            rng <- range(c(s$theta, d$m)) + c(-0.4, 0.4)
            p1 <- ggplot2::ggplot(data.frame(theta = s$theta), ggplot2::aes(y = theta)) +
                ggplot2::geom_histogram(bins = 25, fill = "grey60", colour = "white") + ggplot2::scale_x_reverse() +
                ggplot2::coord_cartesian(ylim = rng) + ggplot2::labs(x = "Persons", y = "Logit") + ggtheme
            # 같은 국면 안에서 가까운 요소는 옆으로 비켜 그린다(라벨 겹침 방지). 비키는 폭은 라벨 길이에 맞춤
            d$col <- 1L; d$x <- as.numeric(d$facet)
            for (f in levels(d$facet)) {
                w <- d$facet == f
                d$col[w] <- .irtStackCols(d$m[w], diff(rng) * 0.04)
                sp <- max(0.22, 0.042 * max(nchar(as.character(d$lab[w]))))
                d$x[w] <- d$x[w] + (d$col[w] - 1) * sp
            }
            nf <- nlevels(d$facet)
            xr <- c(0.6, max(nf + 0.75, max(d$x) + 0.042 * max(nchar(as.character(d$lab))) + 0.1))
            p2 <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = m, label = lab)) +
                ggplot2::geom_point(colour = "#3e6da9", size = 2) +
                ggplot2::geom_text(hjust = -0.2, size = 3.2) + ggplot2::coord_cartesian(ylim = rng, xlim = xr) +
                ggplot2::scale_x_continuous(breaks = seq_len(nf), labels = levels(d$facet)) +
                ggplot2::labs(x = NULL, y = NULL) + ggtheme +
                ggplot2::theme(panel.grid.minor.x = ggplot2::element_blank())
            vp <- grid::viewport(layout = grid::grid.layout(1, 3))
            grid::grid.newpage(); grid::pushViewport(vp)
            print(p1, vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 1))
            print(p2, vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 2:3))
            TRUE
        },

        .plotCat = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            st <- s$st; K <- s$K
            th <- seq(-5, 5, length.out = 201)
            d <- do.call(rbind, lapply(unique(st$scale), function(sc) {
                tau <- st$est[st$scale == sc]
                eta <- sapply(0:K, function(k) k * th - if (k == 0) 0 else sum(tau[seq_len(k)]))
                P <- exp(eta - apply(eta, 1, max)); P <- P / rowSums(P)
                data.frame(scale = sc, theta = rep(th, K + 1), p = as.vector(P), cat = factor(rep(0:K, each = length(th))))
            }))
            p <- ggplot2::ggplot(d, ggplot2::aes(theta, p, colour = cat, linetype = cat)) + ggplot2::geom_line(linewidth = 1) +
                .irtLineScales(K + 1) + ggplot2::labs(x = "θ − facet measures (logit)", y = "Category probability", colour = "Score", linetype = "Score") + ggtheme
            if (length(unique(d$scale)) > 1) p <- p + ggplot2::facet_wrap(~ scale)
            print(p)
            TRUE
        },

        .plotBias = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s) || nrow(s$d) == 0) return(FALSE)
            d <- s$d
            p <- ggplot2::ggplot(d, ggplot2::aes(x = b, y = est)) +
                ggplot2::geom_hline(yintercept = 0, colour = "grey50") +
                ggplot2::geom_pointrange(ggplot2::aes(ymin = est - 1.96 * se, ymax = est + 1.96 * se), colour = "#3e6da9") +
                ggplot2::facet_wrap(~ a) + ggplot2::labs(x = NULL, y = "Bias (logit, ±1.96 SE)") + ggtheme +
                ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
            print(p)
            TRUE
        }
    )
)
