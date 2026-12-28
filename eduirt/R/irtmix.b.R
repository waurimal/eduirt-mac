# 혼합 IRT — multipleGroup(dentype = "mixture-K")
irtmixClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "irtmixClass",
    inherit = irtmixBase,
    private = list(
        # 논문용 결과(APA): 본 분석(.run0) 뒤에 표·그림·결과 기술을 만든다 — R/apa.R, R/apa_build.R
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_irtmix(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,

        .init = function() {
            .apaVis(self)
            self$results$instructions$setContent(paste0('<div style="line-height:1.6">',
                '<p><b>EduIRT — 혼합 IRT</b> (mirt ', utils::packageVersion("mirt"), ')</p><ul>',
                '<li>응답 방식(문항 모수)이 서로 다른 잠재 집단을 찾습니다(Rost, 1990; Mislevy & Verhelst, 1990).</li>',
                '<li>지역 최댓값을 피하려고 무선 시작값으로 여러 번 추정해 로그우도가 가장 큰 해를 씁니다. 시간이 걸립니다.</li>',
                '<li>집단 번호는 추정마다 바뀔 수 있으므로 비율·문항 모수로 집단의 성격을 해석하세요.</li></ul></div>'))
            if (length(self$options$items) > 0 && self$options$plotTrace)
                for (v in self$options$items) self$results$ctrace$addItem(key = v)
        },

        .fitK = function(X, it, K) {
            o <- self$options
            if (K == 1) {
                m <- try(suppressMessages(suppressWarnings(mirt::mirt(X, 1, itemtype = it, verbose = FALSE,
                    technical = list(NCYCLES = o$ncycles)))), silent = TRUE)
                return(if (inherits(m, "try-error")) NULL else m)
            }
            best <- NULL
            for (s in seq_len(o$nstarts)) {
                set.seed(o$seed + s)
                m <- try(suppressMessages(suppressWarnings(mirt::multipleGroup(X, 1, itemtype = it,
                    dentype = paste0("mixture-", K), GenRandomPars = s > 1, verbose = FALSE,
                    technical = list(NCYCLES = o$ncycles)))), silent = TRUE)
                if (inherits(m, "try-error")) next
                if (is.null(best) || mirt::extract.mirt(m, "logLik") > mirt::extract.mirt(best, "logLik")) best <- m
            }
            best
        },

        .entropy = function(P) {
            P <- as.matrix(P); K <- ncol(P)
            if (K < 2) return(NA)
            P <- pmax(P, 1e-12)
            1 - sum(-P * log(P)) / (nrow(P) * log(K))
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
            K <- o$nclass

            mod <- private$.fitK(X, it, K)
            if (is.null(mod)) stop("혼합 모형을 추정하지 못했습니다. 집단 수를 줄이거나 문항 모형을 단순하게(예: Rasch) 바꿔 보세요.")
            P <- as.matrix(mirt::fscores(mod, method = "classify", verbose = FALSE))
            cls <- max.col(P, ties.method = "first")
            cf <- mirt::coef(mod, simplify = TRUE)
            gn <- names(cf)
            pis <- vapply(gn, function(g) { x <- cf[[g]]$class_proportion; if (is.null(x)) NA else as.numeric(x[1, 1]) }, 1)

            rows <- list(c("자료", paste0("N = ", nrow(X), ", 문항 ", ncol(X), "개")),
                c("모형", paste0("혼합 IRT, 잠재 집단 ", K, "개, 문항 모형 ", paste(unique(mirt::extract.mirt(mod, "itemtype")), collapse = ", "))),
                c("추정", paste0("EM, 무선 시작값 ", o$nstarts, "회 중 최대 로그우도 해, ",
                    if (isTRUE(mirt::extract.mirt(mod, "converged"))) "수렴함" else "수렴하지 않음 — 최대 반복 수를 늘려 보세요")),
                c("적합도", paste0("logLik = ", .fmt(mirt::extract.mirt(mod, "logLik")), ", BIC = ", .fmt(mirt::extract.mirt(mod, "BIC")),
                    ", 엔트로피 = ", .fmt(private$.entropy(P), 3))))
            for (i in seq_along(rows)) r$info$addRow(rowKey = i, values = list(name = rows[[i]][1], value = rows[[i]][2]))

            if (o$compareK) {
                for (k in seq_len(K)) {
                    m <- if (k == K) mod else private$.fitK(X, it, k)
                    if (is.null(m)) { r$kcomp$addRow(rowKey = k, values = list(k = k)); next }
                    ent <- if (k == 1) NA else private$.entropy(mirt::fscores(m, method = "classify", verbose = FALSE))
                    r$kcomp$addRow(rowKey = k, values = list(k = k, npar = mirt::extract.mirt(m, "nest"),
                        ll = mirt::extract.mirt(m, "logLik"), aic = mirt::extract.mirt(m, "AIC"), bic = mirt::extract.mirt(m, "BIC"),
                        sabic = mirt::extract.mirt(m, "SABIC"), entropy = ent))
                }
                r$kcomp$setNote("n", "BIC·SABIC가 작을수록 좋음. 엔트로피(0~1)는 1에 가까울수록 집단이 뚜렷이 나뉨(.80 이상이면 양호).")
            }

            for (k in seq_len(K)) {
                r$classes$addRow(rowKey = k, values = list(cls = paste0("집단 ", k), pi = pis[k], n = sum(cls == k),
                    pct = 100 * mean(cls == k), post = if (any(cls == k)) mean(P[cls == k, k]) else NA))
            }
            r$classes$setNote("n", "추정 비율 = 모형의 집단 비율, 배정 = 소속 확률이 가장 큰 집단으로 배정한 인원.")

            irt <- all(it %in% c(NA, "2PL", "Rasch", "3PL", "graded", "gpcm")) || is.null(it)
            cfi <- try(mirt::coef(mod, IRTpars = TRUE, simplify = TRUE), silent = TRUE)
            if (inherits(cfi, "try-error")) cfi <- cf
            if (o$classPars) {
                cols <- unique(unlist(lapply(gn, function(g) colnames(cfi[[g]]$items))))
                cols <- cols[vapply(cols, function(p) {
                    v <- unlist(lapply(gn, function(g) if (p %in% colnames(cfi[[g]]$items)) cfi[[g]]$items[, p] else NA))
                    !(p == "g" && all(v[!is.na(v)] == 0)) && !(p == "u" && all(v[!is.na(v)] == 1))
                }, TRUE)]
                for (p in cols) r$cpars$addColumn(name = make.names(p), title = p, type = "number")
                kk <- 0
                for (j in seq_along(items)) for (g in seq_along(gn)) {
                    kk <- kk + 1
                    m <- cfi[[gn[g]]]$items
                    vals <- list(cls = paste0("집단 ", g), item = items[j])
                    for (p in cols) vals[[make.names(p)]] <- if (p %in% colnames(m)) m[j, p] else NA
                    r$cpars$addRow(rowKey = kk, values = vals)
                }
            }
            if (o$plotProfile) {
                d <- do.call(rbind, lapply(seq_along(gn), function(g) {
                    m <- cfi[[gn[g]]]$items
                    bc <- grep("^b[0-9]*$", colnames(m))
                    b <- if (length(bc) > 0) rowMeans(m[, bc, drop = FALSE]) else -m[, grep("^d", colnames(m))[1]] / m[, "a1"]
                    data.frame(item = items, b = b, cls = paste0("Class ", g, " (", round(100 * pis[g]), "%)"))
                }))
                r$profile$setState(list(d = d))
            }
            if (o$plotTrace) {
                Th <- matrix(seq(-4, 4, length.out = 161))
                for (j in seq_along(items)) {
                    d <- do.call(rbind, lapply(seq_along(gn), function(g) {
                        ei <- mod@ParObjects$pars[[g]]@ParObjects$pars[[j]]
                        Pj <- mirt::probtrace(ei, Th)
                        y <- if (ncol(Pj) == 2) Pj[, 2] else mirt::expected.item(ei, Th, min = 0)
                        data.frame(theta = Th[, 1], y = y, cls = paste0("Class ", g))
                    }))
                    r$ctrace$get(key = items[j])$setState(list(d = d, prob = length(unique(stats::na.omit(X[[j]]))) <= 2))
                }
            }
            if (isTRUE(o$classOut) && r$classOut$isNotFilled()) {
                r$classOut$setRowNums(dd$rn)
                r$classOut$setValues(factor(cls, levels = seq_len(K)))
            }
            if (isTRUE(o$postOut) && r$postOut$isNotFilled()) {
                r$postOut$setRowNums(dd$rn)
                r$postOut$setValues(P[cbind(seq_len(nrow(P)), cls)])
            }
        },

        .plotProfile = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$d
            d$item <- factor(d$item, levels = unique(d$item))
            p <- ggplot2::ggplot(d, ggplot2::aes(item, b, colour = cls, linetype = cls, group = cls)) +
                ggplot2::geom_line(linewidth = 0.9) + ggplot2::geom_point(size = 2) +
                .irtLineScales(length(unique(d$cls))) +
                ggplot2::labs(x = NULL, y = "Item difficulty (b, mean of thresholds)", colour = NULL, linetype = NULL) + ggtheme +
                ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
            print(p)
            TRUE
        },

        .plotCTrace = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            p <- ggplot2::ggplot(s$d, ggplot2::aes(theta, y, colour = cls, linetype = cls)) +
                ggplot2::geom_line(linewidth = 1) + .irtLineScales(length(unique(s$d$cls))) +
                ggplot2::labs(x = expression(theta), y = if (s$prob) "P(X = 1 | θ)" else "Expected item score", colour = NULL, linetype = NULL)
            if (s$prob) p <- p + ggplot2::coord_cartesian(ylim = c(0, 1))
            print(p + ggtheme)
            TRUE
        }
    )
)
