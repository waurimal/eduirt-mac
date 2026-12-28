# 설명적 IRT — 잠재 회귀(mirt covdata/formula), LLTM(itemdesign/item.formula), 다층(mixedmirt random)
irtexplClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "irtexplClass",
    inherit = irtexplBase,
    private = list(
        # 논문용 결과(APA): 본 분석(.run0) 뒤에 표·그림·결과 기술을 만든다 — R/apa.R, R/apa_build.R
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_irtexpl(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,

        .init = function() {
            .apaVis(self)
            self$results$instructions$setContent(paste0('<div style="line-height:1.6">',
                '<p><b>EduIRT — 설명적 IRT</b> (mirt ', utils::packageVersion("mirt"), ')</p><ul>',
                '<li><b>잠재 회귀</b>: 문항과 피험자 공변인(성별·학년·사전점수 등)을 넣으면 θ = β·공변인 + 오차를 문항 모형과 동시에 추정합니다.</li>',
                '<li><b>LLTM</b>(이분 문항): 문항 특성을 한 줄에 하나씩, 문항 순서대로 씁니다. 예)<br>',
                '<code>연산 = 1,1,2,2,3,3,1,2,3,1</code><br><code>그림 = 0,1,0,1,0,1,0,1,0,1</code><br>',
                '난이도 = 특성의 선형 결합으로 설명합니다(Fischer, 1973).</li>',
                '<li><b>다층</b>: 군집 변수(학급·학교)의 무선 절편과 공변인의 고정효과를 넣은 Rasch 다층 모형(mixedmirt, MH-RM 추정, 30초 이상 걸릴 수 있음).</li>',
                '</ul></div>'))
        },

        .run0 = function() {
            o <- self$options
            r <- self$results
            items <- unlist(o$items)
            if (length(items) < 2) return()
            covs <- unlist(o$covs)
            clu <- if (is.null(o$cluster) || !nzchar(o$cluster)) NULL else o$cluster
            if (o$modelType == "lr" && length(covs) == 0) return()
            if (o$modelType == "lltm" && !nzchar(trimws(o$design))) return()
            if (o$modelType == "ml" && is.null(clu)) return()
            r$instructions$setVisible(FALSE)

            dat <- self$data
            useCov <- c(covs, if (o$modelType == "ml") clu)   # 군집 변수는 다층 모형에서만 쓴다
            okc <- if (length(useCov) > 0) stats::complete.cases(dat[, useCov, drop = FALSE]) else rep(TRUE, nrow(dat))
            dat <- dat[okc, , drop = FALSE]
            dd <- .irtX(dat, items)
            X <- .irtApplyKey(dd$X, o$answerKey)
            cov <- dat[rownames(dat) %in% dd$rn, useCov, drop = FALSE]
            cov <- as.data.frame(lapply(cov, function(x) if (is.factor(x) || is.character(x)) factor(x) else as.numeric(x)))
            names(cov) <- useCov
            it <- .irtItemtypes(X, o$itemtype, o$itemtypeSpec)$it
            tech <- list(NCYCLES = o$ncycles)
            fit <- function(...) {
                m <- try(suppressMessages(suppressWarnings(mirt::mirt(...))), silent = TRUE)
                if (inherits(m, "try-error")) stop("모형을 추정하지 못했습니다: ", .irtErr(m))
                m
            }
            rows <- list(c("자료", paste0("N = ", nrow(X), ", 문항 ", ncol(X), "개",
                if (sum(!okc) > 0) paste0(" (공변인·군집 결측 ", sum(!okc), "명 제외)") else "")))
            if (!is.null(clu) && o$modelType != "ml")
                rows[[length(rows) + 1]] <- c("참고", paste0("군집 변수(", clu, ")는 '다층 (무선 절편)' 모형에서만 쓰입니다. 이 모형에는 반영되지 않았습니다."))
            bq <- function(v) paste0("`", v, "`")
            ct <- r$coef

            if (o$modelType == "lr") {
                fml <- stats::as.formula(paste("~", paste(bq(covs), collapse = " + ")))
                m <- fit(X, 1, itemtype = it, covdata = cov, formula = fml, SE = TRUE, verbose = FALSE, technical = tech)
                lb <- mirt::coef(m, printSE = TRUE)$lr.betas
                B <- as.matrix(lb$betas); S <- as.matrix(lb$SE)
                for (i in which(rownames(B) != "(Intercept)")) {
                    est <- B[i, 1]; se <- S[i, 1]
                    z <- if (is.na(se)) NA else est / se
                    ct$addRow(rowKey = i, values = list(term = gsub("`", "", rownames(B)[i]), est = est, se = se, z = z,
                        p = if (is.na(z)) NA else 2 * stats::pnorm(-abs(z))))
                }
                mm <- stats::model.matrix(fml, cov)
                eta <- as.vector(mm %*% B[colnames(mm), 1, drop = FALSE])
                rv <- as.numeric(mirt::coef(m, simplify = TRUE)$cov[1, 1])
                r2 <- stats::var(eta) / (stats::var(eta) + rv)
                ct$setTitle("잠재 회귀 계수 (θ ~ 공변인)")
                ct$setNote("n", paste0("θ = β0 + β·공변인 + ε, ε ~ N(0, ", .fmt(rv), "). 절편은 식별을 위해 0으로 고정. 범주 공변인은 첫 수준이 기준. ",
                    "공변인이 설명하는 θ 분산 비율 R² = ", .fmt(r2, 3), "."))
                rows[[length(rows) + 1]] <- c("모형", paste0("잠재 회귀: θ ~ ", paste(covs, collapse = " + ")))
                r$rand$setVisible(FALSE)
                r$lltmPlot$setVisible(FALSE)
                if (o$compare) {
                    b0 <- fit(X, 1, itemtype = it, verbose = FALSE, technical = tech)
                    private$.compare(list(`공변인 없음` = b0, `잠재 회귀` = m))
                }
                if (o$plotLr) {
                    k <- rownames(B) != "(Intercept)"
                    r$lrPlot$setState(list(d = data.frame(term = gsub("`", "", rownames(B)[k]), est = B[k, 1], se = S[k, 1])))
                }
                private$.items(m, TRUE)
            } else if (o$modelType == "lltm") {
                if (any(vapply(X, function(x) length(unique(stats::na.omit(x))) > 2, TRUE)))
                    stop("LLTM은 이분(0/1) 문항에만 쓸 수 있습니다(mirt 제약).")
                des <- private$.design(o$design, ncol(X))
                fml <- stats::as.formula(paste("~ 1 +", paste(bq(names(des)), collapse = " + ")))
                m <- fit(X, 1, itemtype = "Rasch", itemdesign = des, item.formula = fml, SE = TRUE, verbose = FALSE, technical = tech)
                cf <- mirt::coef(m, printSE = TRUE)[[1]]
                terms <- colnames(stats::model.matrix(fml, des))
                terms <- gsub("`", "", terms)
                k <- 0
                for (tm in terms) {
                    cn <- if (tm %in% colnames(cf)) tm else colnames(cf)[gsub("`", "", colnames(cf)) == tm][1]
                    if (is.na(cn)) next
                    est <- -cf["par", cn]; se <- cf["SE", cn]
                    k <- k + 1
                    ct$addRow(rowKey = k, values = list(term = if (tm == "(Intercept)") "(절편)" else tm, est = est, se = se,
                        z = est / se, p = 2 * stats::pnorm(-abs(est / se))))
                }
                ct$setTitle("LLTM 문항 특성 효과 (난이도 척도)")
                ct$setNote("n", "난이도 b = β0 + Σ βk·특성k (Rasch, θ 분산 추정). 양수면 그 특성이 문항을 어렵게 만듦.")
                rows[[length(rows) + 1]] <- c("모형", paste0("LLTM: 난이도 ~ ", paste(names(des), collapse = " + ")))
                r$rand$setVisible(FALSE)
                r$lrPlot$setVisible(FALSE)
                b0 <- fit(X, 1, itemtype = "Rasch", verbose = FALSE, technical = tech)
                if (o$compare) private$.compare(list(Rasch = b0, LLTM = m))
                rb <- -as.matrix(mirt::coef(b0, simplify = TRUE)$items)[, "d"]
                mmx <- stats::model.matrix(fml, des)
                beta <- vapply(colnames(mmx), function(cn) { c2 <- gsub("`", "", cn); cc <- colnames(cf)[gsub("`", "", colnames(cf)) == c2][1]; -cf["par", cc] }, 1)
                pb <- as.vector(mmx %*% beta)
                if (o$plotLltm) r$lltmPlot$setState(list(d = data.frame(item = names(X), rasch = rb, lltm = pb)))
                ct$setNote("c", paste0("Rasch 난이도와 LLTM 예측 난이도의 상관 r = ", .fmt(stats::cor(rb, pb), 3),
                    " (문항 특성이 난이도 변산을 얼마나 설명하는지). 아래 '문항 모수'는 Rasch 모형."))
                private$.items(b0, TRUE)
            } else {
                if (length(covs) > 0) {
                    fx <- stats::as.formula(paste("~ 0 + items +", paste(bq(covs), collapse = " + ")))
                } else fx <- ~ 0 + items
                rf <- stats::as.formula(paste("~ 1 |", bq(clu)))
                m <- try(.withMirtMH(suppressMessages(suppressWarnings(mirt::mixedmirt(X, covdata = cov, model = 1, fixed = fx,
                    random = rf, itemtype = "Rasch", verbose = FALSE, technical = list(NCYCLES = max(o$ncycles, 2000)))))), silent = TRUE)
                if (inherits(m, "try-error")) stop("다층 모형을 추정하지 못했습니다: ", .irtErr(m))
                cf <- mirt::coef(m, printSE = TRUE)
                c1 <- cf[[1]]
                fixc <- setdiff(colnames(c1), c("a1", "d", "g", "u", "logit(g)", "logit(u)"))
                for (i in seq_along(fixc)) {
                    est <- c1["par", fixc[i]]; se <- c1["SE", fixc[i]]
                    ct$addRow(rowKey = i, values = list(term = gsub("`", "", fixc[i]), est = est, se = se, z = est / se,
                        p = 2 * stats::pnorm(-abs(est / se))))
                }
                ct$setTitle("고정효과 (공변인 → 정답 로짓)")
                if (length(fixc) == 0) ct$setNote("n", "공변인을 넣지 않았습니다.")
                else ct$setNote("n", "Rasch 다층 모형에서 공변인은 모든 문항의 로짓에 같은 크기로 더해지므로 θ에 대한 효과와 같음.")
                rt <- r$rand
                vth <- cf$GroupPars["par", "COV_11"]
                cl <- cf[[clu]]
                vcl <- as.numeric(cl["par", 1]); scl <- if ("SE" %in% rownames(cl)) as.numeric(cl["SE", 1]) else NA
                rt$addRow(rowKey = 1, values = list(term = paste0(clu, " 무선 절편"), var = vcl,
                    lo = max(0, vcl - 1.96 * scl), hi = vcl + 1.96 * scl))
                rt$addRow(rowKey = 2, values = list(term = "개인 θ (잔차)", var = vth,
                    lo = vth - 1.96 * cf$GroupPars["SE", "COV_11"], hi = vth + 1.96 * cf$GroupPars["SE", "COV_11"]))
                rt$setNote("n", paste0("집단 간 비율(ICC) = ", .fmt(vcl / (vcl + vth), 3),
                    ". 신뢰구간은 SE 기반 근사(분산이 0에 가까우면 부정확). MH-RM 추정."))
                rows[[length(rows) + 1]] <- c("모형", paste0("다층 Rasch: 문항 고정 + ", clu, " 무선 절편",
                    if (length(covs) > 0) paste0(" + 공변인 ", paste(covs, collapse = ", ")) else ""))
                rows[[length(rows) + 1]] <- c("군집", paste0(nlevels(factor(cov[[clu]])), "개"))
                r$comp$setVisible(FALSE)
                r$lltmPlot$setVisible(FALSE)
                if (o$plotLr && length(fixc) > 0)
                    r$lrPlot$setState(list(d = data.frame(term = gsub("`", "", fixc), est = c1["par", fixc], se = c1["SE", fixc])))
                r$items$setVisible(FALSE)
            }
            rows[[length(rows) + 1]] <- c("적합도", paste0("logLik = ", .fmt(mirt::extract.mirt(m, "logLik")),
                ", AIC = ", .fmt(mirt::extract.mirt(m, "AIC")), ", BIC = ", .fmt(mirt::extract.mirt(m, "BIC"))))
            for (i in seq_along(rows)) r$info$addRow(rowKey = i, values = list(name = rows[[i]][1], value = rows[[i]][2]))
        },

        # "특성 = 1,0,1,…" (또는 ':') 줄들 → 문항 × 특성 data.frame
        .design = function(txt, J) {
            lines <- trimws(strsplit(gsub("\r", "", gsub(";", "\n", txt, fixed = TRUE)), "\n", fixed = TRUE)[[1]])
            lines <- lines[nzchar(lines)]
            out <- list()
            for (ln in lines) {
                k <- regexpr("[=:]", ln)
                if (k < 1) stop("문항 특성 줄 형식: 특성이름 = 값1, 값2, … (", ln, ")")
                nm <- trimws(substr(ln, 1, k - 1))
                vals <- trimws(strsplit(substr(ln, k + 1, nchar(ln)), "[,[:space:]]+")[[1]])
                vals <- vals[nzchar(vals)]
                if (length(vals) != J) stop("'", nm, "'의 값 개수(", length(vals), ")가 문항 수(", J, ")와 다릅니다.")
                num <- suppressWarnings(as.numeric(vals))
                out[[nm]] <- if (any(is.na(num))) factor(vals, levels = unique(vals)) else num
            }
            as.data.frame(out, check.names = FALSE)
        },

        .compare = function(mods) {
            tb <- self$results$comp
            prev <- NULL
            k <- 0
            for (nm in names(mods)) {
                m <- mods[[nm]]
                ll <- mirt::extract.mirt(m, "logLik"); np <- mirt::extract.mirt(m, "nest")
                vals <- list(model = nm, npar = np, ll = ll, aic = mirt::extract.mirt(m, "AIC"), bic = mirt::extract.mirt(m, "BIC"))
                if (!is.null(prev)) {
                    x2 <- 2 * abs(ll - prev$ll); df <- abs(np - prev$np)
                    vals <- c(vals, list(x2 = x2, df = df, p = if (df > 0) stats::pchisq(x2, df, lower.tail = FALSE) else NA))
                }
                k <- k + 1
                tb$addRow(rowKey = k, values = vals)
                prev <- list(ll = ll, np = np)
            }
            tb$setNote("n", "우도비 검정(두 모형은 위계 관계). AIC·BIC가 작은 쪽이 나음.")
        },

        .items = function(m, irt) {
            tb <- self$results$items
            cf <- try(mirt::coef(m, IRTpars = irt, simplify = TRUE)$items, silent = TRUE)
            if (inherits(cf, "try-error")) cf <- mirt::coef(m, simplify = TRUE)$items
            cf <- as.matrix(cf)
            keep <- vapply(colnames(cf), function(p) !(p == "g" && all(cf[, p] == 0)) && !(p == "u" && all(cf[, p] == 1)), TRUE)
            cf <- cf[, keep, drop = FALSE]
            for (p in colnames(cf)) tb$addColumn(name = make.names(p), title = p, type = "number")
            for (i in seq_len(nrow(cf))) {
                vals <- list(item = rownames(cf)[i])
                for (p in colnames(cf)) vals[[make.names(p)]] <- cf[i, p]
                tb$addRow(rowKey = i, values = vals)
            }
        },

        .plotLltm = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            lim <- range(c(s$d$rasch, s$d$lltm))
            p <- ggplot2::ggplot(s$d, ggplot2::aes(lltm, rasch)) +
                ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
                ggplot2::geom_point(size = 2.4, shape = 21, fill = "white") +
                ggplot2::geom_text(ggplot2::aes(label = item), size = 2.6, vjust = -0.9) +
                ggplot2::coord_equal(xlim = lim, ylim = lim) +
                ggplot2::labs(x = "LLTM predicted difficulty", y = "Rasch difficulty") + ggtheme
            print(p)
            TRUE
        },

        .plotLr = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$d
            d$term <- factor(d$term, levels = rev(d$term))
            p <- ggplot2::ggplot(d, ggplot2::aes(est, term)) +
                ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
                ggplot2::geom_errorbarh(ggplot2::aes(xmin = est - 1.96 * se, xmax = est + 1.96 * se), height = 0.2) +
                ggplot2::geom_point(size = 2.6) +
                ggplot2::labs(x = "Effect on theta (95% CI)", y = NULL) + ggtheme
            print(p)
            TRUE
        }
    )
)
