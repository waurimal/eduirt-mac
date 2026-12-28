# 논문용 결과 — IRT 분석(인터랙티브·syntax) 공통 (engine.R의 .run 끝에서 호출)
.apaEnginePrivate <- list(
    .apaEngine = function(cn, mod, X, spec, nf, fn, uni, th, se, poly, hasNA) {
        o <- self$options
        itypes <- mirt::extract.mirt(mod, "itemtype")
        inames <- mirt::extract.mirt(mod, "itemnames")
        N <- nrow(X); J <- ncol(X)
        uniIRT <- uni && is.null(spec$specific)
        tabs <- character(); paras <- character(); refs <- c("mirt", "maydeu"); lt <- NULL
        tt <- table(itypes)
        mdesc <- paste(paste0(names(tt), if (length(tt) > 1) paste0("(", as.integer(tt), "문항)") else ""), collapse = ", ")
        mlab <- c(Rasch = "Rasch", `2PL` = "2모수 로지스틱(2PL)", `3PL` = "3모수 로지스틱(3PL)", `4PL` = "4모수 로지스틱(4PL)",
                  graded = "등급반응모형(GRM)", gpcm = "일반화 부분점수모형(GPCM)", rsm = "평정척도모형(RSM)", grsm = "평정척도 등급반응모형(GRSM)")
        mtxt <- if (length(tt) == 1 && names(tt) %in% names(mlab)) mlab[[names(tt)]] else mdesc
        conv <- isTRUE(mirt::extract.mirt(mod, "converged"))

        # ---- 표 A: 모형 적합도
        type <- if (o$m2type == "auto") (if (poly) "C2" else "M2*") else o$m2type
        m <- try(suppressWarnings(mirt::M2(mod, type = type)), silent = TRUE)
        if (inherits(m, "try-error") && type != "C2") { type <- "C2"; m <- try(suppressWarnings(mirt::M2(mod, type = "C2")), silent = TRUE) }
        g <- function(nm) if (!inherits(m, "try-error") && nm %in% names(m)) as.numeric(m[[nm]][1]) else NA
        m2 <- if (inherits(m, "try-error")) NA else as.numeric(m[1, 1])
        fitv <- list(ll = .irtNum(mirt::extract.mirt(mod, "logLik")), npar = .irtNum(mirt::extract.mirt(mod, "nest")),
                     aic = .irtNum(mirt::extract.mirt(mod, "AIC")), bic = .irtNum(mirt::extract.mirt(mod, "BIC")))
        df <- data.frame(model = .apaEsc(spec$desc), npar = .apaI(fitv$npar), ll = .apaN(fitv$ll),
            aic = .apaN(fitv$aic), bic = .apaN(fitv$bic), stringsAsFactors = FALSE)
        hdr <- c("모형", "모수 수", "로그우도", "AIC", "BIC")
        if (!is.na(m2)) {
            df <- cbind(df, data.frame(m2 = .apaN(m2), df = .apaI(g("df")), p = .apaP(g("p")),
                rmsea = paste0(.apaN(g("RMSEA"), 3, FALSE), " [", .apaN(g("RMSEA_5"), 3, FALSE), ", ", .apaN(g("RMSEA_95"), 3, FALSE), "]"),
                srmsr = .apaN(g("SRMSR"), 3, FALSE), cfi = .apaN(g("CFI"), 3, FALSE), tli = .apaN(g("TLI"), 3, FALSE), stringsAsFactors = FALSE))
            hdr <- c(hdr, paste0("<i>", sub("\\*", "</i>*", type), if (!grepl("\\*", type)) "</i>" else ""), "<i>df</i>", "<i>p</i>",
                "RMSEA [90% CI]", "SRMSR", "CFI", "TLI")
        }
        tabs <- c(tabs, .apaTable(cn$tab(), "IRT 모형의 적합도", df, hdr,
            note = paste0("<i>N</i> = ", N, ". 모수는 ", if (!is.null(spec$specific)) "EM" else o$method, "으로 추정하였다",
                if (!is.na(m2)) paste0(". ", type, "는 제한정보 적합도 통계량이다(Maydeu-Olivares &amp; Joe, 2014)") else "",
                ". AIC = Akaike 정보 기준, BIC = 베이즈 정보 기준.")))

        # ---- 표 B: 문항 모수(일차원) 또는 요인부하량(다차원)
        sx <- NULL
        padj <- if (!is.null(o$padjust) && o$padjust != "none") o$padjust else "holm"
        sx <- try(as.data.frame(suppressMessages(suppressWarnings(mirt::itemfit(mod, fit_stats = "S_X2", p.adjust = padj,
            na.rm = hasNA)))), silent = TRUE)
        if (inherits(sx, "try-error") || !("S_X2" %in% names(sx))) sx <- NULL
        if (!is.null(sx)) refs <- c(refs, "orlando", if (padj == "holm") "holm")
        aIRT <- NULL; bIRT <- NULL; gIRT <- NULL
        if (uniIRT) {
            cf <- try(mirt::coef(mod, IRTpars = TRUE, printSE = TRUE), silent = TRUE)
            irt <- !inherits(cf, "try-error")
            if (!irt) cf <- mirt::coef(mod, printSE = TRUE)
            cf <- cf[seq_len(J)]
            est <- lapply(cf, function(m) { m <- as.matrix(m); v <- m[1, ]; names(v) <- colnames(m); v })
            ses <- lapply(cf, function(m) { m <- as.matrix(m); if ("SE" %in% rownames(m)) { v <- m["SE", ]; names(v) <- colnames(m); v } else NULL })
            cols <- unique(unlist(lapply(est, names)))
            val <- function(l, j, p) { v <- l[[j]]; if (is.null(v) || !(p %in% names(v))) NA else as.numeric(v[[p]]) }
            allv <- function(p) vapply(seq_len(J), function(j) val(est, j, p), 1)
            cols <- cols[vapply(cols, function(p) {
                v <- allv(p); if (all(is.na(v))) return(FALSE)
                if (p == "g" && all(v[!is.na(v)] == 0)) return(FALSE)
                if (p == "u" && all(v[!is.na(v)] == 1)) return(FALSE)
                if (p == "a" && all(abs(v[!is.na(v)] - 1) < 1e-8) && "Rasch" %in% itypes) return(FALSE)
                TRUE }, TRUE)]
            hasSE <- any(!vapply(ses, is.null, TRUE))
            dd <- data.frame(item = .apaEsc(inames), stringsAsFactors = FALSE)
            hdr <- "문항"
            for (p in cols) {
                v <- allv(p)
                sv <- if (hasSE) vapply(seq_len(J), function(j) val(ses, j, p), 1) else rep(NA, J)
                dd[[p]] <- ifelse(is.na(v), "\u2014", paste0(.apaN(v, 2), ifelse(is.na(sv), "", paste0(" (", .apaN(sv, 2), ")"))))
                hdr <- c(hdr, paste0("<i>", sub("^([a-z]+)([0-9]*)$", "\\1</i><sub>\\2</sub>", p)))
            }
            hdr <- gsub("<sub></sub>", "", hdr)
            if (irt) { aIRT <- if ("a" %in% cols) allv("a") else NULL; bIRT <- if ("b" %in% cols) allv("b") else NULL; gIRT <- if ("g" %in% cols) allv("g") else NULL }
            bcols <- grep("^b[0-9]*$", cols, value = TRUE)
            if (is.null(bIRT) && length(bcols) > 0) bIRT <- unlist(lapply(bcols, allv))
            if (!is.null(sx)) {
                pcol <- grep("^p\\.S_X2", names(sx), value = TRUE)[1]
                mm <- match(inames, as.character(sx$item))
                dd$sx2 <- .apaN(sx$S_X2[mm]); dd$sdf <- .apaI(sx$df.S_X2[mm]); dd$sp <- .apaP(sx[[pcol]][mm])
                hdr <- c(hdr, "<i>S</i>-<i>X</i>\u00b2", "<i>df</i>", "<i>p</i>")
            }
            tabs <- c(tabs, .apaTable(cn$tab(), paste0("문항 모수 추정값", if (!is.null(sx)) "과 문항 적합도" else ""), dd, hdr,
                spanner = if (!is.null(sx)) list(c("문항 적합도", ncol(dd) - 2, ncol(dd))) else NULL,
                note = paste0(if (irt) paste0("IRT 모수화. <i>a</i> = 변별도, <i>b</i> = 난이도",
                        if (length(bcols) > 1 || any(grepl("^b[0-9]+$", cols))) "(<i>b</i><sub>k</sub> = 범주 경계)" else "",
                        if ("g" %in% cols) ", <i>g</i> = 추측도" else "", if ("u" %in% cols) ", <i>u</i> = 상한" else "")
                    else "기울기-절편 모수화. <i>a</i> = 기울기, <i>d</i> = 절편",
                    if (hasSE) ". 괄호 안은 표준오차" else "",
                    ". 능력 척도는 <i>N</i>(0, 1)로 고정하였다",
                    if (!is.null(sx)) paste0(". <i>S</i>-<i>X</i>\u00b2(Orlando &amp; Thissen, 2000)의 <i>p</i>는 ",
                        switch(padj, holm = "Holm 방법으로", BH = "Benjamini-Hochberg 방법으로", bonferroni = "Bonferroni 방법으로", paste0(padj, " 방법으로")),
                        " 다중비교 보정한 값이다") else "", ".")))
        } else {
            rot <- if (isTRUE(spec$efa)) o$rotate else "none"
            s <- try(suppressMessages(mirt::summary(mod, rotate = rot, verbose = FALSE)), silent = TRUE)
            if (!inherits(s, "try-error")) {
                L <- as.matrix(s$rotF); h2 <- as.numeric(s$h2)
                main <- apply(abs(L), 1, which.max)
                lm <- abs(L[cbind(seq_len(nrow(L)), main)])
                w <- inames[lm < .30]
                lt <- paste0("표준화 요인부하량은 표 ", cn$t + 1, "에 제시하였다. 각 문항이 가장 크게 부하한 요인의 부하량은 ",
                    .apaIda(.apaRange(lm, 2, FALSE)), ". 부하량이 .30보다 작은 문항은 ", if (length(w) == 0) "없었다" else .apaIda(.apaList(w)), ".",
                    if (!is.null(s$fcor) && ncol(L) > 1) { P <- as.matrix(s$fcor); paste0(" 요인 간 상관은 ", .apaIda(paste(.apaN(P[upper.tri(P)], 2, FALSE), collapse = ", ")), ".") } else "")
                dd <- data.frame(item = .apaEsc(inames), stringsAsFactors = FALSE)
                for (f in seq_len(ncol(L))) {
                    v <- L[, f]
                    dd[[paste0("f", f)]] <- ifelse(abs(v) < 1e-8, "", ifelse(abs(v) >= .30, paste0("<b>", .apaN(v, 2, FALSE), "</b>"), .apaN(v, 2, FALSE)))
                }
                dd$h2 <- .apaN(h2, 2, FALSE)
                tabs <- c(tabs, .apaTable(cn$tab(), "표준화 요인부하량과 공통성", dd,
                    c("문항", .apaEsc(colnames(L)[seq_len(ncol(L))]), "<i>h</i>\u00b2"),
                    note = paste0(if (isTRUE(spec$efa)) paste0("탐색적 모형, ", rot, " 회전. ") else "",
                        "절댓값 .30 이상인 부하량은 굵게 표시하였다. <i>h</i>\u00b2 = 공통성.",
                        if (!is.null(s$fcor) && ncol(L) > 1) {
                            P <- as.matrix(s$fcor); k <- which(upper.tri(P), arr.ind = TRUE)
                            paste0(" 요인 간 상관: ", paste0(colnames(L)[k[, 1]], "\u2013", colnames(L)[k[, 2]], " = ", .apaN(P[k], 2, FALSE), collapse = ", "), ".")
                        } else "")))
            }
        }

        # ---- 신뢰도·정보
        mr <- if (uniIRT) .irtNum(mirt::marginal_rxx(mod)) else NA
        er <- NA
        if (!is.null(th) && !is.null(se)) {
            e <- try(mirt::empirical_rxx(cbind(th, se)), silent = TRUE)
            if (!inherits(e, "try-error")) er <- as.numeric(e)
        }
        figs <- list(); ti <- NULL
        if (nf == 1) {
            Th <- matrix(seq(-4, 4, length.out = 161))
            I <- mirt::testinfo(mod, Th)
            ti <- data.frame(theta = Th[, 1], info = I, fac = fn[1])
            figs[[1]] <- .apaFigState(".plotTif", list(d = ti), cn$fig(), "검사정보함수와 측정의 표준오차",
                note = "실선은 검사정보, 점선은 측정의 표준오차(SE = 1/\u221aI)이다.")
            if (J <= 30) {
                tr <- lapply(seq_len(J), function(j) {
                    ei <- mirt::extract.item(mod, j); P <- mirt::probtrace(ei, Th)
                    y <- if (ncol(P) == 2) P[, 2] else mirt::expected.item(ei, Th, min = min(X[[j]], na.rm = TRUE))
                    data.frame(theta = Th[, 1], y = y, item = inames[j], fac = fn[1])
                })
                figs[[2]] <- .apaFigState(".plotApaIcc", list(d = do.call(rbind, tr), ylab = if (poly) "Expected item score" else "P(\u03b8)", prob = !poly),
                    cn$fig(), if (poly) "문항 기대점수 곡선" else "문항특성곡선", note = "곡선 하나가 문항 하나이다.")
            }
        }

        # ---- 결과 기술
        refs <- c(refs, "toland", if (!is.null(aIRT)) "baker")
        est <- if (!is.null(spec$specific)) "EM 알고리즘" else o$method
        paras <- c(paras, paste0(N, "명의 ", J, "개 문항 응답에 ", .apaJ(mtxt, "을", "를"), " 적용하였다. ",
            if (nf > 1) paste0("요인은 ", nf, "개이며, 모형 구조는 ", .apaIda(.apaEsc(if (!is.null(spec$apa)) spec$apa else spec$desc)), ". ") else "",
            "모수는 R의 mirt 패키지(Chalmers, 2012)에서 ", .apaJ(est, "을", "를"), " 써서 추정하였고, ",
            mirt::extract.mirt(mod, "iterations"), "회 반복 후 ", if (conv) "수렴하였다" else "수렴하지 않았다(결과 해석에 주의가 필요하다)", ".",
            " 분석과 보고는 IRT 분석 지침(Toland, 2014)에 따라 모형 적합도, 지역 독립성, 문항 모수와 문항 적합도, 신뢰도와 검사정보의 순서로 정리하였다.",
            if (hasNA) paste0(" 결측 응답 ", sum(is.na(X)), "칸은 완전정보 추정으로 처리하였다.") else ""))
        if (!is.na(m2)) {
            refs <- c(refs, "maydeu2013")
            fw <- .apaFitWord(g("RMSEA"), g("SRMSR"))
            last <- if (!is.na(g("CFI"))) paste0(", CFI = ", .apaN(g("CFI"), 3, FALSE)) else ""
            paras <- c(paras, paste0("모형 적합도 지수는 <i>", type, "</i>(", .apaI(g("df")), ") = ", .apaN(m2), ", ", .apaPtxt(g("p")),
                ", RMSEA = ", .apaN(g("RMSEA"), 3, FALSE), " [90% CI ", .apaN(g("RMSEA_5"), 3, FALSE), ", ", .apaN(g("RMSEA_95"), 3, FALSE), "], ",
                .apaIda(paste0("SRMSR = ", .apaN(g("SRMSR"), 3, FALSE), last)), "(표 ", cn$t - length(tabs) + 1, "). ",
                "RMSEA와 SRMSR이 .05 이하이면 근사 적합이 좋다고 보는 기준(Maydeu-Olivares, 2013; Maydeu-Olivares &amp; Joe, 2014)에 비추어 모형 적합도는 ", fw, ".",
                if (!is.na(g("p")) && g("p") < .05) paste0(" ", type, " 검정은 유의하였으나, 표본이 크면 작은 불일치도 유의해지므로 근사 적합 지수를 함께 보았다.") else ""))
        }
        if (nf == 1 && is.null(spec$specific)) {
            q3 <- try(suppressMessages(suppressWarnings(mirt::residuals(mod, type = "Q3", verbose = FALSE))), silent = TRUE)
            if (!inherits(q3, "try-error") && is.matrix(q3) && nrow(q3) == J) {
                q3 <- as.matrix(q3); ut <- which(upper.tri(q3), arr.ind = TRUE); v <- q3[ut]
                crit <- mean(v, na.rm = TRUE) + 0.2
                hit <- which(v > crit)
                pairs <- if (length(hit) > 0) paste0(inames[ut[hit, 1]], "–", inames[ut[hit, 2]])[order(-v[hit])] else character()
                refs <- c(refs, "yen", "christensen")
                paras <- c(paras, paste0("지역 독립성은 문항 쌍의 잔차 상관 <i>Q</i><sub>3</sub>(Yen, 1984)로 점검하였다. <i>Q</i><sub>3</sub>의 평균은 ",
                    .apaN(mean(v, na.rm = TRUE), 2, FALSE), ", 최댓값은 ", .apaN(max(v, na.rm = TRUE), 2, FALSE), "이었고, 평균보다 .20 이상 큰 값을 지역 의존의 신호로 보는 기준(Christensen, Makransky, &amp; Horton, 2017)으로 ",
                    if (length(pairs) == 0) "지역 의존이 의심되는 문항 쌍은 없었다." else paste0(length(pairs), "개 문항 쌍(", .apaList(pairs, 5), ")에서 지역 의존이 의심되었다. 이 문항들은 같은 지문·소재를 공유하는지 확인하고, 필요하면 testlet 모형이나 문항 묶음을 고려한다.")))
            }
        }
        if (!is.null(aIRT) || !is.null(bIRT)) {
            s1 <- character()
            if (!is.null(aIRT) && stats::sd(aIRT, na.rm = TRUE) > 1e-6) {
                lab <- .apaAword(aIRT)
                low <- inames[lab %in% c("음수", "매우 낮음", "낮음")]
                s1 <- c(s1, paste0("변별도 <i>a</i>의 범위는 ", .apaIda(paste0(.apaRange(aIRT), "(<i>M</i> = ", .apaN(mean(aIRT, na.rm = TRUE)), ", <i>SD</i> = ",
                    .apaN(stats::sd(aIRT, na.rm = TRUE)), ")")), ". Baker(2001)의 기준으로 ", sum(lab %in% c("보통")), "개 문항은 보통, ",
                    sum(lab %in% c("높음", "매우 높음")), "개 문항은 높음 이상이었고, ",
                    if (length(low) > 0) paste0("변별도가 낮은(<i>a</i> &lt; 0.65) 문항은 ", .apaIda(.apaList(low))) else "변별도가 낮은 문항(<i>a</i> &lt; 0.65)은 없었다", "."))
            }
            if (!is.null(bIRT)) {
                mb <- mean(bIRT, na.rm = TRUE)
                s1 <- c(s1, paste0(if (poly) "범주 경계 모수 <i>b</i>" else "난이도 <i>b</i>", "의 범위는 ", .apaRo(paste0(.apaRange(bIRT), "(<i>M</i> = ", .apaN(mb), ")")), " ",
                    if (mb < -0.5) "검사가 대체로 쉬운 편이었다" else if (mb > 0.5) "검사가 대체로 어려운 편이었다" else "문항이 평균 능력 근처에 고르게 놓였다", "."))
            }
            if (!is.null(gIRT)) s1 <- c(s1, paste0("추측도 <i>g</i>의 범위는 ", .apaIda(.apaRange(gIRT, 2, FALSE)), "."))
            paras <- c(paras, paste0("문항 모수 추정값은 표 ", cn$t, "에 제시하였다. ", paste(s1, collapse = " ")))
        }
        if (!is.null(lt)) paras <- c(paras, lt)
        if (!is.null(sx)) {
            pcol <- grep("^p\\.S_X2", names(sx), value = TRUE)[1]
            bad <- as.character(sx$item[!is.na(sx[[pcol]]) & sx[[pcol]] < .05])
            paras <- c(paras, paste0("문항 적합도를 <i>S</i>-<i>X</i>\u00b2(Orlando &amp; Thissen, 2000)로 검정한 결과, ",
                if (padj == "holm") "Holm(1979)" else padj, " 보정 후 ",
                if (length(bad) == 0) "유의수준 .05에서 모형과 어긋나는 문항은 없었다." else
                    paste0("유의수준 .05에서 ", .apaI2(if (length(bad) == 1) bad else paste0(.apaList(bad), "(", length(bad), "개)")),
                        " 모형과 어긋났다. ", if (length(bad) == 1) "이 문항은" else "이 문항들은", " 문항 내용과 경험적 문항특성곡선을 함께 검토할 필요가 있다.")))
        }
        rel <- character()
        if (!is.na(mr)) rel <- c(rel, paste0("주변 신뢰도 ", .apaN(mr, 2, FALSE)))
        if (!is.na(er[1])) rel <- c(rel, paste0(o$scoreMethod, " 추정값의 경험적 신뢰도 ",
            if (length(er) > 1) paste(paste0(fn[seq_along(er)], " ", .apaN(er, 2, FALSE)), collapse = ", ") else .apaN(er, 2, FALSE)))
        if (length(rel) > 0) paras <- c(paras, paste0("신뢰도는 ", .apaIda(paste(rel, collapse = ", ")), ".",
            if (!is.null(ti)) {
                k <- which.max(ti$info); rx <- ti$info / (ti$info + 1); ok <- ti$theta[rx >= .80]
                paste0(" 검사정보는 \u03b8 = ", .apaN(ti$theta[k]), "에서 가장 컸으며(<i>I</i> = ", .apaN(ti$info[k]), ", <i>SE</i> = ", .apaN(1 / sqrt(ti$info[k])), "), ",
                    if (length(ok) > 0) paste0("조건부 신뢰도가 .80 이상(<i>I</i> \u2265 4)인 구간은 \u03b8 = ", .apaIda(paste0(.apaN(min(ok)), "~", .apaN(max(ok)))))
                    else "조건부 신뢰도가 .80에 이르는 구간은 없었다",
                    "(그림 ", cn$f - length(figs) + 1, "). 이 구간 밖의 학생은 측정 오차가 커지므로 점수 해석에 주의가 필요하다.")
            } else ""))
        private$.apaSet(tabs, figs, paras, refs)
    }
)
