# Rasch 분석 (추정 방식 비교) — CMLE(eRm)·MMLE(TAM)·JMLE(TAM), infit·outfit, 분리 신뢰도, Andersen LR
irtraschClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "irtraschClass",
    inherit = irtraschBase,
    private = list(
        # 논문용 결과(APA): 본 분석(.run0) 뒤에 표·그림·결과 기술을 만든다 — R/apa.R, R/apa_build.R
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_irtrasch(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,

        .init = function() {
            .apaVis(self)
            self$results$instructions$setContent(paste0('<div style="line-height:1.6">',
                '<p><b>EduIRT — Rasch 분석 (추정 방식 비교)</b> (eRm ', utils::packageVersion("eRm"), ', TAM ', utils::packageVersion("TAM"), ')</p><ul>',
                '<li>같은 Rasch 계열 모형(이분 Rasch, PCM, RSM)을 세 가지 최대우도 방식으로 추정해 나란히 봅니다.</li>',
                '<li><b>CMLE</b>(조건부): 원점수가 θ의 충분통계량이라는 Rasch 성질을 써서 θ 없이 문항 모수를 추정(eRm). 능력 분포 가정이 없음.</li>',
                '<li><b>MMLE</b>(주변): θ ~ N(μ, σ²)를 가정하고 적분해 추정(TAM). 대부분의 IRT 소프트웨어 방식.</li>',
                '<li><b>JMLE</b>(결합): 문항과 피험자 모수를 번갈아 추정(TAM, 편향 보정 J/(J−1)). 문항 수가 적으면 치우침.</li>',
                '<li>점수는 0부터 시작하도록 자동으로 맞춥니다. 세 방식의 척도 원점이 달라 비교표는 문항 평균 0으로 맞춰 보여 줍니다.</li></ul></div>'))
        },

        .run0 = function() {
            o <- self$options
            r <- self$results
            items <- unlist(o$items)
            if (length(items) < 3) return()
            r$instructions$setVisible(FALSE)
            dd <- .irtX(self$data, items)
            X <- .irtApplyKey(dd$X, o$answerKey)
            X <- as.data.frame(lapply(X, function(v) v - min(v, na.rm = TRUE)))
            names(X) <- items
            ncat <- vapply(X, function(v) max(v, na.rm = TRUE) + 1, 1)
            if (any(ncat < 2)) stop("응답이 한 가지뿐인 문항이 있습니다: ", paste(items[ncat < 2], collapse = ", "))
            poly <- any(ncat > 2)
            mtype <- if (!poly) "RM" else if (o$model == "rsm") "RSM" else "PCM"
            if (mtype == "RSM" && length(unique(ncat)) > 1) stop("RSM은 모든 문항의 범주 수가 같아야 합니다.")
            meth <- unlist(o$methods)
            if (length(meth) == 0) return()
            hasNA <- anyNA(X)

            fits <- list()
            # ---- CMLE (eRm)
            # RSM은 eRm(nlm)이 자주 발산해 psychotools::rsmodel(같은 조건부 최대우도)로 추정
            if (mtype == "RSM" && "cml" %in% meth) {
                e <- try(suppressMessages(suppressWarnings(psychotools::rsmodel(as.matrix(X)))), silent = TRUE)
                if (inherits(e, "try-error")) stop("CMLE(psychotools)를 추정하지 못했습니다: ", .irtErr(e))
                fits$rsmCml <- e
            } else if ("cml" %in% meth || o$fitMethod == "cml" || o$lrTest || o$waldTest || o$plotLR) {
                e <- try(suppressMessages(suppressWarnings(switch(mtype, RM = eRm::RM(X), PCM = eRm::PCM(X)))), silent = TRUE)
                if (inherits(e, "try-error")) stop("CMLE(eRm)를 추정하지 못했습니다: ", .irtErr(e))
                fits$cml <- e
            }
            # ---- MMLE (TAM)
            if ("mml" %in% meth || o$fitMethod == "mml" || mtype == "RSM" || o$plotWright || isTRUE(o$wleOut)) {
                m <- try(suppressMessages(suppressWarnings(TAM::tam.mml(X, irtmodel = if (mtype == "RM") "1PL" else mtype,
                    verbose = FALSE))), silent = TRUE)
                if (inherits(m, "try-error")) stop("MMLE(TAM)를 추정하지 못했습니다: ", .irtErr(m))
                fits$mml <- m
            }
            # ---- JMLE (TAM)
            if ("jml" %in% meth) {
                A <- if (mtype == "RSM") TAM::designMatrices(resp = X, modeltype = "RSM")$A else NULL
                j <- try(suppressMessages(suppressWarnings(utils::capture.output(jj <- TAM::tam.jml(X, A = A, verbose = FALSE)))), silent = TRUE)
                if (inherits(j, "try-error")) stop("JMLE(TAM)를 추정하지 못했습니다: ", .irtErr(j))
                fits$jml <- jj
            }

            loc <- private$.locations(fits, mtype, items, ncat)
            rows <- list(c("자료", paste0("N = ", nrow(X), ", 문항 ", ncol(X), "개", if (hasNA) paste0(", 결측 ", sum(is.na(X)), "칸") else "")),
                c("모형", switch(mtype, RM = "이분 Rasch 모형", PCM = "부분점수모형 (PCM)", RSM = "평정척도모형 (RSM)")),
                c("추정 방식", paste(c(cml = if (mtype == "RSM") "CMLE (psychotools)" else "CMLE (eRm)", mml = "MMLE (TAM)", jml = "JMLE (TAM)")[intersect(c("cml", "mml", "jml"), meth)], collapse = ", ")))
            if (!is.null(fits$rsmCml))
                rows[[length(rows) + 1]] <- c("CMLE 적합", paste0("조건부 로그우도 = ", .fmt(as.numeric(stats::logLik(fits$rsmCml))),
                    ". RSM의 적합도·분리 신뢰도는 MMLE 기준, Andersen·Wald 검정은 이분·PCM에서만"))
            if (!is.null(fits$cml)) {
                nex <- length(fits$cml$it.ex %||% integer(0))
                rows[[length(rows) + 1]] <- c("CMLE 적합", paste0("조건부 로그우도 = ", .fmt(fits$cml$loglik), ", 모수 ", fits$cml$npar, "개"))
            }
            if (!is.null(fits$mml))
                rows[[length(rows) + 1]] <- c("MMLE 적합", paste0("로그우도 = ", .fmt(fits$mml$ic$loglike), ", AIC = ", .fmt(fits$mml$ic$AIC),
                    ", BIC = ", .fmt(fits$mml$ic$BIC), ", 능력 분산 = ", .fmt(as.numeric(fits$mml$variance)[1])))
            for (i in seq_along(rows)) r$info$addRow(rowKey = i, values = list(name = rows[[i]][1], value = rows[[i]][2]))

            # ---- 비교표
            et <- r$est
            ms <- intersect(c("cml", "mml", "jml"), meth)
            lab <- c(cml = "CMLE", mml = "MMLE", jml = "JMLE")
            for (k in ms) {
                et$addColumn(name = k, title = "난이도", type = "number", superTitle = lab[k])
                et$addColumn(name = paste0(k, "_se"), title = "SE", type = "number", superTitle = lab[k])
            }
            for (i in seq_along(items)) {
                v <- list(item = items[i])
                for (k in ms) { v[[k]] <- loc[[k]]$b[i]; v[[paste0(k, "_se")]] <- loc[[k]]$se[i] }
                et$addRow(rowKey = i, values = v)
            }
            if (length(ms) >= 2) {
                B <- sapply(ms, function(k) loc[[k]]$b)
                cc <- stats::cor(B)
                pr <- utils::combn(ms, 2)
                txt <- paste(apply(pr, 2, function(p) paste0(lab[p[1]], "–", lab[p[2]], " r = ", .fmt(cc[p[1], p[2]], 3),
                    ", 표준편차 비 ", .fmt(stats::sd(B[, p[2]]) / stats::sd(B[, p[1]]), 3))), collapse = "; ")
                et$setNote("c", paste0(txt, ". JMLE는 문항이 적을수록 난이도를 바깥쪽으로 늘려 추정하는 경향이 있습니다(표준편차 비 > 1)."))
            }
            et$setNote("n", paste0(if (poly) "다분 문항의 난이도 = 범주 문턱의 평균(위치). " else "",
                "각 방식의 난이도를 문항 평균 0으로 옮겨 비교함(척도 원점은 임의). 양수일수록 어려움."))
            r$cmpPlot$setState(list(d = do.call(rbind, lapply(ms, function(k) data.frame(item = items, b = loc[[k]]$b, method = lab[k])))))

            # ---- 범주 문턱
            if (o$thresholds && poly) private$.thresholds(fits, o$fitMethod, mtype, items, ncat)
            else r$thr$setVisible(FALSE)

            # ---- 적합도·신뢰도
            fm <- if (o$fitMethod == "cml" && !is.null(fits$cml)) "cml" else "mml"
            if (o$itemfit) private$.itemfit(fits, fm, items)
            if (o$sepRel) private$.sep(fits, fm, loc, X)

            # ---- Andersen LR / Wald
            if ((o$lrTest || o$waldTest || o$plotLR) && mtype == "RSM") {
                r$lr$setNote("e", "RSM은 Andersen·Wald 검정을 제공하지 않습니다(PCM으로 바꾸어 검정하세요).")
            } else if (o$lrTest || o$waldTest || o$plotLR) {
                split <- o$lrSplit
                if (split == "var") {
                    if (is.null(o$splitVar)) stop("집단 나누기 변수를 넣으세요.")
                    sv <- self$data[[o$splitVar]][match(dd$rn, rownames(self$data))]
                    if (anyNA(sv)) stop("집단 나누기 변수에 결측이 있습니다.")
                    split <- as.vector(sv)
                }
                private$.andersen(fits$cml, split, items, mtype)
            }

            # ---- Wright map, WLE 저장
            if (o$plotWright || isTRUE(o$wleOut)) {
                w <- suppressMessages(suppressWarnings(TAM::tam.wle(fits$mml, progress = FALSE)))
                th <- w$theta
                if (o$plotWright) {
                    thr <- if (poly) private$.tamThr(fits$mml, mtype, items, ncat) else NULL
                    r$wright$setState(list(theta = th[is.finite(th)], b = loc$mml_raw, items = items, thr = thr))
                }
                if (isTRUE(o$wleOut) && r$wleOut$isNotFilled()) {
                    r$wleOut$setRowNums(dd$rn)
                    r$wleOut$setValues(th)
                }
            }
        },

        # 방식별 문항 위치(평균 0으로 맞춤)와 SE
        .locations = function(fits, mtype, items, ncat) {
            J <- length(items)
            out <- list()
            ctr <- function(b) b - mean(b, na.rm = TRUE)
            if (!is.null(fits$rsmCml)) {
                ip <- psychotools::itempar(fits$rsmCml)
                out$cml <- list(b = ctr(as.numeric(ip)), se = as.numeric(sqrt(diag(stats::vcov(ip)))))
            }
            if (!is.null(fits$cml)) {
                e <- fits$cml
                if (mtype == "RM") {
                    b <- -e$betapar; se <- e$se.beta
                } else {
                    tt <- eRm::thresholds(e)$threshtable[[1]]
                    b <- tt[, "Location"]; se <- rep(NA_real_, J)
                }
                out$cml <- list(b = ctr(as.numeric(b)), se = as.numeric(se))
            }
            for (k in c("mml", "jml")) {
                f <- fits[[k]]
                if (is.null(f)) next
                xsi <- if (k == "mml") f$xsi$xsi else as.numeric(f$xsi)
                sxi <- if (k == "mml") f$xsi$se.xsi else as.numeric(f$errorP)
                if (mtype == "RM") { b <- xsi[seq_len(J)]; se <- sxi[seq_len(J)] }
                else if (mtype == "RSM") { b <- xsi[seq_len(J)]; se <- sxi[seq_len(J)] }
                else {
                    st <- cumsum(c(0, ncat - 1))
                    b <- vapply(seq_len(J), function(j) mean(xsi[(st[j] + 1):st[j + 1]]), 1); se <- rep(NA_real_, J)
                }
                if (k == "mml") out$mml_raw <- b
                out[[k]] <- list(b = ctr(b), se = se)
            }
            out
        },

        # TAM 범주 문턱(δ_jk, Masters 방식)
        .tamThr = function(m, mtype, items, ncat) {
            xsi <- m$xsi$xsi; J <- length(items); K <- max(ncat) - 1
            T <- matrix(NA_real_, J, K)
            if (mtype == "RSM") {
                tau <- xsi[(J + 1):length(xsi)]
                tau <- c(tau, -sum(tau))[seq_len(K)]
                for (j in seq_len(J)) T[j, ] <- xsi[j] + tau
            } else {
                st <- cumsum(c(0, ncat - 1))
                for (j in seq_len(J)) T[j, seq_len(ncat[j] - 1)] <- xsi[(st[j] + 1):st[j + 1]]
            }
            T
        },

        .thresholds = function(fits, fm, mtype, items, ncat) {
            tb <- self$results$thr
            K <- max(ncat) - 1
            if (fm == "cml" && !is.null(fits$rsmCml)) {
                T <- do.call(rbind, psychotools::threshpar(fits$rsmCml, type = "mode"))
                note <- "CMLE(psychotools) 범주 문턱(인접 두 범주의 확률이 같아지는 θ). RSM은 모든 문항이 같은 문턱 간격을 공유합니다."
            } else if (fm == "cml" && !is.null(fits$cml)) {
                th <- eRm::thresholds(fits$cml)
                tt <- th$threshtable[[1]]
                T <- tt[, -1, drop = FALSE]
                note <- "CMLE(eRm) 범주 문턱(Andrich/Masters 문턱: 인접 두 범주의 확률이 같아지는 θ). 문턱이 순서대로 커지지 않으면(무질서) 범주 통합을 검토하세요."
            } else {
                T <- private$.tamThr(fits$mml, mtype, items, ncat)
                note <- "MMLE(TAM) 범주 문턱(δ, 인접 두 범주의 확률이 같아지는 θ). 문턱이 순서대로 커지지 않으면(무질서) 범주 통합을 검토하세요."
            }
            for (k in seq_len(K)) tb$addColumn(name = paste0("t", k), title = paste0("τ", k), type = "number")
            tb$addColumn(name = "dis", title = "순서", type = "text")
            for (j in seq_along(items)) {
                v <- list(item = items[j])
                tj <- as.numeric(T[j, ])
                for (k in seq_len(K)) v[[paste0("t", k)]] <- tj[k]
                ok <- stats::na.omit(tj)
                v$dis <- if (length(ok) > 1 && any(diff(ok) < 0)) "무질서" else ""
                tb$addRow(rowKey = j, values = v)
            }
            tb$setNote("n", note)
        },

        .itemfit = function(fits, fm, items) {
            tb <- self$results$ifit
            if (fm == "cml") {
                pp <- suppressWarnings(eRm::person.parameter(fits$cml))
                f <- eRm::itemfit(pp)
                vals <- data.frame(outfit = f$i.outfitMSQ, outz = f$i.outfitZ, infit = f$i.infitMSQ, inz = f$i.infitZ)
                tb$setNote("n", "CMLE(eRm) 기준. MSQ 0.5~1.5면 측정에 쓸 만함(Linacre), 1보다 크면 예상 밖 응답(잡음), 작으면 지나치게 예측 가능. 극단 점수(만점·0점) 피험자는 제외하고 계산.")
                nm <- rownames(f$i.fit) %||% names(f$i.outfitMSQ)
                idx <- match(items, nm); if (anyNA(idx)) idx <- seq_along(items)
                vals <- vals[idx, , drop = FALSE]
            } else {
                f <- suppressMessages(TAM::msq.itemfit(fits$mml))$itemfit
                vals <- data.frame(outfit = f$Outfit, outz = f$Outfit_t, infit = f$Infit, inz = f$Infit_t)
                tb$setNote("n", "MMLE(TAM) 기준(사후 θ 표집으로 계산한 평균제곱). MSQ 0.5~1.5면 측정에 쓸 만함, 1보다 크면 잡음, 작으면 지나치게 예측 가능.")
            }
            for (j in seq_along(items))
                tb$addRow(rowKey = j, values = list(item = items[j], outfit = vals$outfit[j], outz = vals$outz[j],
                    infit = vals$infit[j], inz = vals$inz[j]))
        },

        .sepRow = function(tb, key, name, est, se) {
            ok <- is.finite(est) & is.finite(se)
            est <- est[ok]; se <- se[ok]
            sdo <- stats::sd(est); rmse <- sqrt(mean(se^2))
            tv <- max(sdo^2 - rmse^2, 0)
            g <- sqrt(tv) / rmse
            tb$addRow(rowKey = key, values = list(facet = name, sd = sdo, rmse = rmse, g = g, strata = (4 * g + 1) / 3,
                rel = tv / sdo^2))
        },

        .sep = function(fits, fm, loc, X) {
            tb <- self$results$sep
            if (fm == "cml") {
                pp <- suppressWarnings(eRm::person.parameter(fits$cml))
                th <- pp$thetapar[[1]]; se <- pp$se.theta[[1]]
                # eRm은 극단 점수 피험자의 θ를 외삽하므로 SE가 있는 사람만
                private$.sepRow(tb, 1, "피험자", as.numeric(th[names(se)]), as.numeric(se))
                b <- loc$cml$b; sb <- loc$cml$se
            } else {
                w <- suppressMessages(suppressWarnings(TAM::tam.wle(fits$mml, progress = FALSE)))
                private$.sepRow(tb, 1, "피험자", w$theta, w$error)
                b <- loc$mml$b; sb <- loc$mml$se
            }
            if (all(is.na(sb))) {
                tb$addRow(rowKey = 2, values = list(facet = "문항"))
                tb$setNote("i", "다분 문항의 위치 SE가 없어 문항 분리 지수는 생략했습니다.")
            } else private$.sepRow(tb, 2, "문항", b, sb)
            tb$setNote("n", paste0("분리 신뢰도 = (관찰 분산 − 오차 분산) / 관찰 분산(Wright & Masters, 1982). 분리 지수 G = 참 SD / RMSE, ",
                "층 수 = (4G + 1)/3: 통계적으로 구별되는 수준의 수. 피험자 분리 신뢰도는 KR-20·α와 비슷하게 읽음(극단 점수 제외)."))
        },

        .andersen = function(e, split, items, mtype) {
            o <- self$options
            r <- self$results
            lr <- try(suppressWarnings(eRm::LRtest(e, splitcr = split, se = TRUE)), silent = TRUE)
            if (inherits(lr, "try-error")) { r$lr$setNote("e", paste0("우도비 검정을 할 수 없습니다: ", .irtErr(lr))); return() }
            if (o$lrTest) {
                r$lr$addRow(rowKey = 1, values = list(test = paste0("집단 나누기: ",
                    if (is.character(split) && length(split) == 1) c(median = "원점수 중앙값", mean = "원점수 평균")[split] else "변수"),
                    lr = lr$LR, df = lr$df, p = lr$pvalue))
                r$lr$setNote("n", paste0("Andersen(1973): 두 하위 집단의 조건부 우도를 합친 것과 전체의 차이. ",
                    "유의하면 집단에 따라 문항 난이도가 달라 Rasch의 모수 불변성(특수 객관성)이 깨졌다는 뜻 — 변별도가 문항마다 다른 자료에서 흔함."))
            }
            bl <- lr$betalist
            if (o$plotLR && length(bl) == 2) {
                d <- data.frame(b1 = -bl[[1]], b2 = -bl[[2]], lab = sub("^beta ", "", names(bl[[1]])))
                s1 <- lr$selist[[1]] %||% rep(NA, nrow(d)); s2 <- lr$selist[[2]] %||% rep(NA, nrow(d))
                d$s1 <- s1; d$s2 <- s2
                r$lrPlot$setState(list(d = d, nm = names(bl)))
            }
            if (o$waldTest) {
                w <- try(suppressWarnings(eRm::Waldtest(e, splitcr = split)), silent = TRUE)
                if (inherits(w, "try-error")) { r$wald$setNote("e", paste0("Wald 검정을 할 수 없습니다: ", .irtErr(w))); return() }
                ct <- w$coef.table
                b1 <- -w$betapar1; b2 <- -w$betapar2
                for (i in seq_len(nrow(ct)))
                    r$wald$addRow(rowKey = i, values = list(item = sub("^beta ", "", rownames(ct)[i]),
                        b1 = b1[i], b2 = b2[i], z = ct[i, 1], p = ct[i, 2]))
                r$wald$setNote("n", paste0("Fischer & Scheiblechner(1970) Wald 검정: 두 집단의 문항 모수 차이. ",
                    if (mtype != "RM") "다분 문항은 범주 모수마다 한 줄. " else "", "|z| > 1.96이면 그 문항이 집단에 따라 다르게 기능(DIF 후보)."))
            }
        },

        .plotCompare = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$d
            d$item <- factor(d$item, levels = rev(unique(d$item)))
            # 방식별 점을 문항 줄 안에서 위아래로 조금씩 비켜 그린다(값이 같아도 세 방식이 다 보이게)
            ms <- unique(d$method); k <- length(ms)
            off <- if (k > 1) seq(0.22, -0.22, length.out = k) else 0
            d$y <- as.numeric(d$item) + off[match(d$method, ms)]
            d$method <- factor(d$method, levels = ms)
            rng <- stats::aggregate(b ~ item, data = d, FUN = range)
            seg <- data.frame(y = as.numeric(rng$item), lo = rng$b[, 1], hi = rng$b[, 2])
            p <- ggplot2::ggplot(d, ggplot2::aes(b, y)) +
                ggplot2::geom_segment(data = seg, ggplot2::aes(x = lo, xend = hi, y = y, yend = y), inherit.aes = FALSE,
                    colour = "grey75", linewidth = 2.2, lineend = "round") +
                ggplot2::geom_point(ggplot2::aes(colour = method, shape = method), size = 2.2) + .irtLineScales(k) +
                ggplot2::scale_shape_manual(values = c(16, 17, 15)[seq_len(k)]) +
                ggplot2::scale_y_continuous(breaks = seq_along(levels(d$item)), labels = levels(d$item),
                    expand = ggplot2::expansion(add = 0.6)) +
                ggplot2::labs(x = "Item difficulty (logit, centred)", y = NULL, colour = NULL, shape = NULL) + ggtheme +
                ggplot2::theme(panel.grid.minor.y = ggplot2::element_blank())
            print(p)
            TRUE
        },

        .plotLR = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$d
            lim <- range(c(d$b1, d$b2), na.rm = TRUE) + c(-0.3, 0.3)
            p <- ggplot2::ggplot(d, ggplot2::aes(b1, b2)) +
                ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
                ggplot2::geom_point(size = 2) + ggplot2::geom_text(ggplot2::aes(label = lab), size = 3, vjust = -0.8) +
                ggplot2::coord_equal(xlim = lim, ylim = lim) +
                ggplot2::labs(x = paste0("Difficulty: group ", s$nm[1]), y = paste0("Difficulty: group ", s$nm[2])) + ggtheme
            if (all(is.finite(d$s1)) && all(is.finite(d$s2)))
                p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = b2 - 1.96 * s2, ymax = b2 + 1.96 * s2), width = 0, alpha = .4) +
                    ggplot2::geom_errorbarh(ggplot2::aes(xmin = b1 - 1.96 * s1, xmax = b1 + 1.96 * s1), height = 0, alpha = .4)
            print(p)
            TRUE
        },

        .plotWright = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            th <- s$theta
            poly <- !is.null(s$thr)
            it <- if (poly) {
                T <- s$thr
                data.frame(item = rep(s$items, ncol(T)), b = as.vector(T), k = rep(seq_len(ncol(T)), each = nrow(T)))
            } else data.frame(item = s$items, b = s$b, lab = s$items)
            it <- it[is.finite(it$b), ]
            rng <- range(c(th, it$b)) + c(-0.3, 0.3)
            p1 <- ggplot2::ggplot(data.frame(theta = th), ggplot2::aes(y = theta)) +
                ggplot2::geom_histogram(bins = 30, fill = "grey60", colour = "white") +
                ggplot2::scale_x_reverse() + ggplot2::coord_cartesian(ylim = rng) +
                ggplot2::labs(x = "Persons", y = "Logit (WLE)") + ggtheme
            if (poly) {
                # 다분: 문항마다 한 열, 문턱은 번호(1, 2, ...)로만 — 라벨이 많아도 읽히게
                it$item <- factor(it$item, levels = s$items)
                p2 <- ggplot2::ggplot(it, ggplot2::aes(x = item, y = b)) +
                    ggplot2::geom_line(ggplot2::aes(group = item), colour = "grey80") +
                    ggplot2::geom_point(colour = "#3e6da9", size = 1.6) +
                    ggplot2::geom_text(ggplot2::aes(label = k), size = 2.6, hjust = -0.6) +
                    ggplot2::coord_cartesian(ylim = rng) +
                    ggplot2::labs(x = "Items (thresholds 1, 2, ...)", y = NULL) + ggtheme +
                    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5, size = 8))
            } else {
                # 이분: 가까운 문항은 옆 열로(라벨 겹침 방지)
                it$col <- .irtStackCols(it$b, diff(rng) * 0.04)
                nc <- max(it$col)
                tsz <- if (nc <= 4) 3 else if (nc <= 6) 2.5 else 2.1
                it$x <- it$col - 1
                p2 <- ggplot2::ggplot(it, ggplot2::aes(x = x, y = b, label = lab)) +
                    ggplot2::geom_point(colour = "#3e6da9", size = 1.6) +
                    ggplot2::geom_text(hjust = -0.18, size = tsz) + ggplot2::coord_cartesian(ylim = rng, xlim = c(-0.15, nc + 0.05)) +
                    ggplot2::labs(x = "Items", y = NULL) + ggtheme +
                    ggplot2::theme(axis.text.x = ggplot2::element_blank(), axis.ticks.x = ggplot2::element_blank())
            }
            vp <- grid::viewport(layout = grid::grid.layout(1, 2))
            grid::grid.newpage(); grid::pushViewport(vp)
            print(p1, vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 1))
            print(p2, vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 2))
            TRUE
        }
    )
)
