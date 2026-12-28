# 인지진단 모형 — GDINA 패키지(G-DINA·DINA·DINO·A-CDM·LLM·R-RUM), DIF는 CDM 패키지(gdina.dif)
cdmClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "cdmClass",
    inherit = cdmBase,
    private = list(
        # 논문용 결과(APA): 본 분석(.run0) 뒤에 표·그림·결과 기술을 만든다 — R/apa.R, R/apa_build.R
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_cdm(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,

        .init = function() {
            .apaVis(self)
            self$results$instructions$setContent(paste0('<div style="line-height:1.6">',
                '<p><b>EduIRT — 인지진단 모형</b> (GDINA ', utils::packageVersion("GDINA"), ')</p><ul>',
                '<li>0/1 문항을 넣고, 아래 상자에 <b>Q행렬</b>(문항 × 인지요소, 그 문항을 풀려면 필요한 인지요소 = 1)을 한 줄에 한 문항씩 쓴 뒤 <b>실행</b>을 누르세요.</li>',
                '<li>예) <code>item_01: 1 0 0 0</code> 또는 <code>1100</code>. 첫 줄에 <code>인지요소: 분수 개념, 통분, 받아내림, 약분</code>처럼 이름을 줄 수 있습니다. <code>#</code> 뒤는 주석.</li>',
                '<li>인지요소 K개 → 숙달 프로파일(잠재 집단) 2<sup>K</sup>개. 결과는 학생마다 인지요소별 숙달 확률과 프로파일입니다.</li>',
                '<li>모형: <b>DINA</b>(필요한 인지요소를 모두 가져야 정답, 추측·실수), <b>DINO</b>(하나만 있어도), <b>A-CDM·LLM·R-RUM</b>(인지요소 효과가 더해짐), <b>G-DINA</b>(상호작용까지 모두, 나머지를 포함하는 일반 모형).</li>',
                '<li><b>다분 문항</b>(0·1·2점 등 부분 점수)이 있으면 <b>순차 모형</b>(Ma & de la Torre, 2016)으로 추정합니다: 0→1점, 1→2점의 각 단계를 넘을 확률에 따로 Q행렬 줄을 줍니다. ',
                '같은 문항 이름을 단계 수만큼 이어 쓰세요(예: <code>item_11: 0 1 0 0</code> 다음 줄 <code>item_11: 0 0 1 0</code>). 한 줄만 쓰면 모든 단계에 같은 인지요소를 씁니다.</li>',
                '</ul></div>'))
            o <- self$options
            if (o$plotItem) for (v in o$items) self$results$itemPlots$addItem(key = v)
        },

        # Q행렬 텍스트 → list(Q, labels)
        .parseQ = function(txt, items, H = rep(1L, length(items))) {
            txt <- gsub("\r", "", if (is.null(txt)) "" else txt)
            lines <- trimws(strsplit(txt, "\n", fixed = TRUE)[[1]])
            labs <- NULL
            rows <- list(); nms <- character(); lno <- integer()
            for (li in seq_along(lines)) {
                ln <- lines[li]
                if (!nzchar(ln)) next
                l2 <- sub("^#\\s*", "", ln)
                if (grepl("^(인지요소|속성|attributes?)\\s*:", l2, ignore.case = TRUE)) {
                    labs <- trimws(strsplit(sub("^[^:]*:", "", l2), ",", fixed = TRUE)[[1]])
                    labs <- labs[nzchar(labs)]
                    next
                }
                if (startsWith(ln, "#")) next
                ln <- trimws(sub("#.*$", "", ln))
                nm <- ""
                if (grepl(":", ln, fixed = TRUE)) { nm <- trimws(sub(":.*$", "", ln)); ln <- sub("^[^:]*:", "", ln) }
                v <- trimws(ln)
                tok <- if (grepl("^[01]+$", v)) strsplit(v, "")[[1]] else strsplit(v, "[,[:space:]]+")[[1]]
                tok <- tok[nzchar(tok)]
                num <- suppressWarnings(as.numeric(tok))
                if (length(num) == 0 || any(is.na(num)) || any(!num %in% c(0, 1)))
                    stop(li, "번째 줄", if (nzchar(nm)) paste0("(", nm, ")") else "", "을 읽을 수 없습니다 — 0과 1만 쓸 수 있습니다: ", ln)
                rows[[length(rows) + 1]] <- num; nms <- c(nms, nm); lno <- c(lno, li)
            }
            if (length(rows) == 0) return(NULL)
            K <- unique(lengths(rows))
            if (length(K) > 1) {
                len <- lengths(rows)
                k0 <- as.integer(names(which.max(table(len))))
                bad <- which(len != k0)
                stop("인지요소 수가 다른 줄이 있습니다(대부분의 줄은 ", k0, "개): ",
                    paste0(lno[bad], "번째 줄", ifelse(nzchar(nms[bad]), paste0("(", nms[bad], ")"), ""), " ", len[bad], "개", collapse = ", "))
            }
            Q0 <- do.call(rbind, rows)
            J <- length(items)
            rpl <- character()
            # 다분 문항(H > 1)은 순차 모형: 한 줄 = 한 단계(0→1, 1→2, …). 한 줄만 주면 모든 단계에 같은 q벡터
            if (all(nzchar(nms)) && all(nms %in% items)) {
                if (!all(items %in% nms)) stop("Q행렬에 없는 문항: ", paste(setdiff(items, nms), collapse = ", "))
                idx <- integer(); it <- integer()
                for (j in seq_len(J)) {
                    w <- which(nms == items[j]); n <- length(w)
                    if (H[j] == 1 && n > 1) stop(items[j], "은(는) 0/1 문항인데 Q행렬 줄이 ", n, "개입니다(",
                        paste0(lno[w], collapse = ", "), "번째 줄).")
                    if (H[j] > 1 && !n %in% c(1, H[j])) stop(items[j], "의 점수는 0~", H[j], "점이라 Q행렬 줄이 1개(모든 단계에 같은 인지요소) 또는 ",
                        H[j], "개(단계마다 한 줄)여야 합니다. 지금 ", n, "개(", paste0(lno[w], collapse = ", "), "번째 줄).")
                    if (H[j] > 1 && n == 1) { w <- rep(w, H[j]); rpl <- c(rpl, items[j]) }
                    idx <- c(idx, w); it <- c(it, rep(j, length(w)))
                }
                Q <- Q0[idx, , drop = FALSE]
            } else if (nrow(Q0) == sum(H)) {
                Q <- Q0; it <- rep(seq_len(J), H)
            } else if (nrow(Q0) == J) {
                Q <- Q0[rep(seq_len(J), H), , drop = FALSE]; it <- rep(seq_len(J), H); rpl <- items[H > 1]
            } else {
                stop("Q행렬 줄 수(", nrow(Q0), ")가 넣은 문항 수(", J, ")", if (any(H > 1)) paste0(" 또는 다분 문항의 단계까지 센 줄 수(", sum(H), ")") else "",
                    "와 다릅니다.")
            }
            step <- stats::ave(it, it, FUN = seq_along)
            lab <- ifelse(H[it] > 1, paste0(items[it], " (", step, "단계)"), items[it])
            if (any(rowSums(Q) == 0)) stop("어떤 인지요소도 요구하지 않는 문항이 있습니다: ", paste(lab[rowSums(Q) == 0], collapse = ", "))
            if (any(colSums(Q) == 0)) stop("어느 문항에도 쓰이지 않는 인지요소가 있습니다(열 ", paste(which(colSums(Q) == 0), collapse = ", "), ").")
            colnames(Q) <- paste0("A", seq_len(K)); rownames(Q) <- lab
            if (is.null(labs) || length(labs) != K) labs <- rep("", K)
            labs <- sub("^A[0-9]+\\s+", "", labs)
            list(Q = Q, labs = labs, it = it, step = step, lab = lab, seq = any(H > 1), rpl = rpl)
        },

        .models = function(J, items) {
            o <- self$options
            mod <- rep(o$model, J)
            spec <- trimws(if (is.null(o$modelSpec)) "" else o$modelSpec)
            if (nzchar(spec)) {
                for (p in trimws(strsplit(spec, ";", fixed = TRUE)[[1]])) {
                    if (!nzchar(p)) next
                    k <- regexpr(":", p, fixed = TRUE)
                    if (k < 1) stop("문항별 모형 형식: 모형: 문항들 (", p, ")")
                    ty <- toupper(trimws(substr(p, 1, k - 1)))
                    ty <- c(GDINA = "GDINA", `G-DINA` = "GDINA", DINA = "DINA", DINO = "DINO", ACDM = "ACDM", `A-CDM` = "ACDM",
                        LLM = "LLM", RRUM = "RRUM", `R-RUM` = "RRUM")[ty]
                    if (is.na(ty)) stop("모형 이름을 알 수 없습니다: ", substr(p, 1, k - 1))
                    its <- .irtParseItems(substr(p, k + 1, nchar(p)), items)
                    mod[match(its, items)] <- ty
                }
            }
            mod
        },

        .hier = function(K, labs) {
            txt <- trimws(if (is.null(self$options$hierarchy)) "" else self$options$hierarchy)
            if (!nzchar(txt)) return(NULL)
            idx <- function(t) {
                t <- trimws(t)
                if (grepl("^[0-9]+$", t)) return(as.integer(t))
                if (grepl("^A[0-9]+$", t, ignore.case = TRUE)) return(as.integer(sub("^A", "", toupper(t))))
                w <- match(t, labs); if (is.na(w)) stop("인지요소 위계에서 인지요소를 찾을 수 없습니다: ", t); w
            }
            out <- list()
            for (p in trimws(strsplit(txt, "[;\n]")[[1]])) {
                if (!nzchar(p)) next
                ch <- trimws(strsplit(p, ">", fixed = TRUE)[[1]])
                if (length(ch) < 2) stop("인지요소 위계 형식: A1 > A2 (선수 인지요소 > 후속 인지요소)")
                for (i in seq_len(length(ch) - 1)) out[[length(out) + 1]] <- c(idx(ch[i]), idx(ch[i + 1]))
            }
            if (any(unlist(out) > K | unlist(out) < 1)) stop("인지요소 위계의 번호가 인지요소 수(", K, ")를 넘습니다.")
            out
        },

        .fit = function(Y, Q, model, att.dist = NULL) {
            o <- self$options
            K <- ncol(Q)
            args <- list(dat = Y, Q = Q, model = model, verbose = 0, mono.constraint = isTRUE(o$mono),
                att.dist = if (is.null(att.dist)) o$attDist else att.dist)
            hs <- private$.hierCache
            if (!is.null(hs)) args$att.str <- hs
            sq <- private$.sq
            if (!is.null(sq)) { args$Q <- cbind(sq$it, sq$step, Q); args$sequential <- TRUE }
            m <- try(suppressMessages(suppressWarnings(do.call(GDINA::GDINA, args))), silent = TRUE)
            if (inherits(m, "try-error")) stop("인지진단 모형을 추정하지 못했습니다: ", .irtErr(m))
            m
        },

        .hierCache = NULL,
        .sq = NULL,

        .run0 = function() {
            o <- self$options
            r <- self$results
            items <- unlist(o$items)
            if (length(items) < 2) return()
            dd <- .irtX(self$data, items)
            Y <- .irtApplyKey(dd$X, o$answerKey)
            if (any(vapply(Y, function(v) any(!is.na(v) & (v < 0 | v != round(v))), TRUE)))
                stop("인지진단 분석에는 0/1(또는 0, 1, 2, … 부분 점수)로 채점된 문항이 필요합니다(선다형 원자료는 정답 키로 채점).")
            H <- vapply(Y, function(v) as.integer(max(v, na.rm = TRUE)), 1L)
            if (any(H < 1)) stop("모든 학생이 0점인 문항이 있습니다: ", paste(items[H < 1], collapse = ", "))
            gap <- vapply(seq_along(Y), function(j) !all(0:H[j] %in% Y[[j]]), TRUE)
            if (any(gap)) stop("점수가 0부터 빠짐없이 이어지지 않는 문항이 있습니다(순차 모형은 모든 점수가 나와야 함): ",
                paste(items[gap], collapse = ", "), " — 빈 점수를 합치거나 다시 매기세요.")
            qq <- tryCatch(private$.parseQ(o$code, items, H), error = function(e) e)
            if (inherits(qq, "error")) {
                # 입력 실수는 오류(Debug 스택) 대신 안내 상자로 보여 준다
                msg <- gsub("&", "&amp;", conditionMessage(qq), fixed = TRUE)
                msg <- gsub("<", "&lt;", gsub(">", "&gt;", msg, fixed = TRUE), fixed = TRUE)
                r$instructions$setContent(paste0('<div style="border:1px solid #e3a2a2;background:#fdf1f1;color:#8a1c1c;',
                    'padding:8px 12px;border-radius:3px;line-height:1.6;margin-bottom:8px"><b>Q행렬을 확인해 주세요.</b><br>',
                    msg, '</div>'))
                r$instructions$setVisible(TRUE)
                return()
            }
            if (is.null(qq)) return()
            r$instructions$setVisible(FALSE)
            Q <- qq$Q; labs <- qq$labs; K <- ncol(Q); J <- length(items)
            isSeq <- qq$seq; rl <- qq$lab; R <- nrow(Q)
            private$.sq <- if (isSeq) list(it = qq$it, step = qq$step) else NULL
            an <- colnames(Q)
            alab <- ifelse(nzchar(labs), labs, an)
            private$.hierCache <- private$.hier(K, labs)
            if (!is.null(private$.hierCache) && o$attDist == "higher.order")
                stop("인지요소 위계와 고차 인지요소 분포는 함께 쓸 수 없습니다(GDINA 패키지 제약). 인지요소 분포를 '포화'로 두거나 위계를 비우세요.")
            model <- private$.models(J, items)[qq$it]   # 순차 모형은 단계(줄)마다 같은 문항의 모형
            m <- private$.fit(Y, Q, model)
            mf <- if (o$absFit) try(suppressMessages(GDINA::modelfit(m)), silent = TRUE) else NULL
            ca <- try(suppressMessages(GDINA::CA(m)), silent = TRUE)
            if (!inherits(ca, "try-error") && is.null(ca$gamma_k)) {
                # 이전 GDINA(2.9.x)는 일관성을 주지 않음 → 사후확률로 계산(Wang 외, 2015; GDINA 2.13과 같은 식)
                mpc <- as.matrix(GDINA::personparm(m, "mp"))
                Pc <- exp(GDINA::indlogPost(m))
                ca$gamma_k <- colMeans(mpc^2 + (1 - mpc)^2)
                ca$gamma <- mean(rowSums(Pc^2))
            }

            # ---- 모형 정보
            tm <- table(model)
            rows <- list(c("자료", paste0("N = ", nrow(Y), ", 문항 ", J, "개", if (isSeq) paste0("(다분 ", sum(H > 1), "개, 단계 ", R, "개)") else "",
                    ", 인지요소 ", K, "개 (잠재 집단 ", 2^K, "개)", if (anyNA(Y)) paste0(", 결측 ", sum(is.na(Y)), "칸") else "")),
                c("문항 모형", paste0(if (isSeq) "순차 " else "", paste(paste0(names(tm), " ", as.integer(tm), "개"), collapse = ", "),
                    if (isSeq) " (단계 기준)" else "")),
                c("인지요소 분포", paste0(c(saturated = "포화", higher.order = "고차(Rasch형 고차 잠재 특성)", independent = "인지요소 독립")[o$attDist],
                    if (!is.null(private$.hierCache)) paste0(", 인지요소 위계 ", paste(vapply(private$.hierCache, function(h) paste0(an[h[1]], "→", an[h[2]]), ""), collapse = ", "),
                        " (허용 잠재 집단 ", nrow(GDINA::extract(m, "attributepattern")), "개)") else "",
                    if (isTRUE(o$mono)) ", 단조성 제약" else "")),
                c("추정", paste0("주변최대우도 EM, 반복 ", GDINA::extract(m, "nitr"), "회, ",
                    if (isTRUE(GDINA::extract(m, "convergence"))) "수렴함" else "수렴하지 않음")))
            if (isSeq) rows[[length(rows) + 1]] <- c("참고", paste0("다분 문항은 순차 모형(Ma & de la Torre, 2016): 점수 h−1을 받은 학생이 h점으로 넘어갈 확률(단계)을 ",
                "그 단계의 q벡터로 모형화. 문항 모수·Q행렬 타당화·모형 선택·DIF는 단계마다 나옵니다."))
            for (i in seq_along(rows)) r$info$addRow(rowKey = i, values = list(name = rows[[i]][1], value = rows[[i]][2]))

            # ---- Q행렬
            for (k in seq_len(K)) r$qtab$addColumn(name = an[k], title = an[k], type = "integer")
            for (j in seq_len(R)) {
                v <- list(item = rl[j]); for (k in seq_len(K)) v[[an[k]]] <- Q[j, k]
                r$qtab$addRow(rowKey = j, values = v)
            }
            if (any(nzchar(labs))) r$qtab$setNote("n", paste(paste0(an, " = ", alab), collapse = ", "))
            if (length(qq$rpl)) r$qtab$setNote("r", paste0(paste(qq$rpl, collapse = ", "), ": Q행렬 한 줄을 모든 단계에 썼습니다."))

            # ---- 상대 적합도
            private$.fitRow(r$fit, 1, paste(unique(model), collapse = "+"), m, nrow(Y))

            # ---- 절대 적합도
            if (o$absFit) {
                if (inherits(mf, "try-error") || is.null(mf)) r$abs$setNote("e", paste0("절대 적합도를 계산할 수 없습니다: ", .irtErr(mf)))
                else {
                    r$abs$setRow(rowNo = 1, values = list(m2 = mf$M2, df = mf$M2.df, p = mf$M2.pvalue, rmsea = mf$RMSEA2,
                        lo = mf$RMSEA2.CI[1], hi = mf$RMSEA2.CI[2], srmsr = mf$SRMSR))
                    r$abs$setNote("n", paste0(if (isSeq) "다분 문항이 있어 M2 대신 순서형 자료용 Mord(GDINA 패키지)를 계산. " else "", "Maydeu-Olivares & Joe(2006)의 M2. RMSEA2 < .03(Maydeu-Olivares & Joe, 2014의 엄격한 기준) 또는 < .05, SRMSR < .05면 적합이 좋은 편."))
                }
            }

            # ---- 문항 모수
            private$.pars(m, model, rl, Q)

            # ---- 인지요소 숙달률·잠재 집단·분류 정확도
            prev <- GDINA::extract(m, "prevalence")$all[, "Level1"]
            hasCA <- !inherits(ca, "try-error")
            if (o$prevTab) {
                for (k in seq_len(K)) r$prev$addRow(rowKey = k, values = list(att = an[k], label = alab[k], p = prev[k],
                    acc = if (hasCA) ca$tau_k[k] else NA, cons = if (hasCA) ca$gamma_k[k] else NA))
                r$prev$setNote("n", "숙달률 = 그 인지요소를 숙달한 학생의 추정 비율. 분류 정확도 = 추정 분류가 참 숙달 상태와 일치할 기대 확률, 일관성 = 같은 검사를 두 번 치를 때 같은 분류가 나올 기대 확률(Wang 외, 2015).")
            }
            pat <- GDINA::extract(m, "attributepattern")
            pstr <- apply(pat, 1, paste, collapse = "")
            pri <- as.numeric(GDINA::extract(m, "att.prior"))
            map <- GDINA::personparm(m, "MAP")
            mapstr <- apply(as.matrix(map[, an, drop = FALSE]), 1, paste, collapse = "")
            if (o$classTab) {
                ord <- seq_along(pstr)
                if (length(ord) > 32) ord <- order(-pri)[1:32]
                for (i in seq_along(ord)) {
                    k <- ord[i]
                    has <- which(pat[k, ] == 1)
                    r$classes$addRow(rowKey = i, values = list(pattern = pstr[k],
                        label = if (length(has) == 0) "(없음)" else paste(alab[has], collapse = ", "),
                        prop = pri[k], n = sum(mapstr == pstr[k]),
                        acc = if (hasCA && pstr[k] %in% names(ca$tau_l)) ca$tau_l[pstr[k]] else NA))
                }
                r$classes$setNote("n", paste0("프로파일의 자리는 ", paste(an, collapse = ", "), " 순서(1 = 숙달). ",
                    if (length(pstr) > 32) "비율이 큰 32개만 표시. " else "", "MAP = 사후확률이 가장 큰 프로파일로 배정."))
            }
            if (o$accTab && hasCA) {
                r$acc$addRow(rowKey = 1, values = list(level = "프로파일(검사) 수준", acc = ca$tau, cons = ca$gamma))
                for (k in seq_len(K)) r$acc$addRow(rowKey = k + 1, values = list(level = paste0("인지요소 ", an[k], if (nzchar(labs[k])) paste0(" (", labs[k], ")") else ""),
                    acc = ca$tau_k[k], cons = ca$gamma_k[k]))
                r$acc$setNote("n", "Iaconangelo(2017)·Wang 외(2015) 방식의 추정값. 인지요소 수준 정확도가 .90 이상이면 개인 진단 보고에 쓸 만하다고 보는 경우가 많음.")
            } else if (o$accTab) r$acc$setNote("e", paste0("분류 정확도를 계산할 수 없습니다: ", .irtErr(ca)))

            # ---- 고차
            if (o$attDist == "higher.order") {
                lam <- try(stats::coef(m, "lambda"), silent = TRUE)
                if (!inherits(lam, "try-error")) for (k in seq_len(K))
                    r$ho$addRow(rowKey = k, values = list(att = paste0(an[k], if (nzchar(labs[k])) paste0(" (", labs[k], ")") else ""),
                        slope = lam[k, 1], int = lam[k, 2]))
                r$ho$setNote("n", "P(인지요소 k 숙달 | θ) = logistic(기울기·θ + 절편), θ ~ N(0, 1)인 일반 능력(de la Torre & Douglas, 2004). 기본은 기울기를 같게 둔 Rasch형. 절편이 클수록 숙달하기 쉬운 인지요소.")
            } else r$ho$setVisible(FALSE)

            # ---- 문항 적합도
            if (o$itemFit && isSeq) r$ifit$setNote("e", "다분 문항이 있는 순차 모형에서는 문항 적합도를 계산하지 않습니다(GDINA 패키지 미지원). 절대 적합도·Q행렬 타당화를 보세요.")
            else if (o$itemFit) {
                it <- try(suppressMessages(GDINA::itemfit(m)), silent = TRUE)
                if (inherits(it, "try-error")) r$ifit$setNote("e", .irtErr(it))
                else {
                    f <- it$max.itemlevel.fit
                    for (j in seq_len(J)) r$ifit$addRow(rowKey = j, values = list(item = items[j], rmax = f[j, "max[z.r]"],
                        rp = f[j, "adj.pvalue.max[z.r]"], lmax = f[j, "max[z.logOR]"], lp = f[j, "adj.pvalue.max[z.logOR]"]))
                    r$ifit$setNote("n", "Chen 외(2013): 이 문항과 다른 문항의 관찰·기대 상관(또는 로그 오즈비) 차이 가운데 가장 큰 z와 Holm 조정 p. 조정 p < .05면 그 문항이 모형과 맞지 않음(Q행렬 오류·모형 오류 의심).")
                }
            }

            # 포화 G-DINA가 필요한 분석
            mG <- NULL
            needG <- o$qval || o$itemModel || o$compareModels
            if (needG) mG <- if (all(model == "GDINA") && o$attDist == "saturated" && !isTRUE(o$mono)) m else private$.fit(Y, Q, "GDINA", "saturated")

            if (o$qval) private$.qval(mG, rl, Q)
            if (o$itemModel) private$.itemModel(mG, rl, Q)
            if (o$compareModels) private$.compareModels(Y, Q, mG)
            if (o$dif) private$.dif(Y, Q, model, dd, rl)

            # ---- 학생별 숙달 확률
            mp <- as.matrix(GDINA::personparm(m, "mp"))
            colnames(mp) <- an
            if (o$plotPrev) r$prevPlot$setState(list(d = data.frame(att = an, lab = alab, p = prev)))
            if (o$plotItem) {
                cp <- if (isSeq) GDINA::extract(m, "catprob.parm") else stats::coef(m, "itemprob")
                for (j in seq_len(J)) {
                    w <- which(qq$it == j)
                    d <- do.call(rbind, lapply(w, function(k) {
                        pj <- cp[[k]]
                        data.frame(g = sub("^P\\((.*)\\)$", "\\1", names(pj)), p = as.numeric(pj),
                            step = paste0("Step ", qq$step[k], " (", paste(an[Q[k, ] == 1], collapse = ", "), ")"))
                    }))
                    r$itemPlots$get(key = items[j])$setState(list(d = d, req = paste(an[Q[w[1], ] == 1], collapse = ", "),
                        model = model[w[1]], multi = length(w) > 1))
                }
            }
            if (o$plotCluster) {
                if (is.null(o$cluster)) r$clusterTab$setNote("e", "학급 변수를 넣으세요.")
                else {
                    cl <- as.character(self$data[[o$cluster]][match(dd$rn, rownames(self$data))])
                    for (k in seq_len(K)) r$clusterTab$addColumn(name = an[k], title = alab[k], type = "number")
                    lv <- sort(unique(stats::na.omit(cl)))
                    agg <- t(vapply(lv, function(l) colMeans(mp[cl %in% l, , drop = FALSE]), numeric(K)))
                    if (K == 1) agg <- t(agg)
                    for (i in seq_along(lv)) {
                        v <- list(cl = lv[i], n = sum(cl %in% lv[i])); for (k in seq_len(K)) v[[an[k]]] <- agg[i, k]
                        r$clusterTab$addRow(rowKey = i, values = v)
                    }
                    r$clusterTab$setNote("n", "학급 학생들의 인지요소별 숙달 확률 평균. 낮은 칸이 그 학급에서 보충 지도가 필요한 인지요소.")
                    r$clusterPlot$setState(list(d = data.frame(cl = rep(lv, K), att = rep(alab, each = length(lv)), p = as.vector(agg))))
                }
            }
            if (o$student > 0) {
                i <- match(as.character(o$student), dd$rn)
                if (is.na(i)) r$stuTab$setNote("e", paste0(o$student, "행은 분석에 들어간 사례가 아닙니다(행 번호 확인)."))
                else {
                    for (k in seq_len(K)) r$stuTab$addRow(rowKey = k, values = list(att = an[k], label = alab[k], p = mp[i, k],
                        dec = if (mp[i, k] >= .8) "숙달" else if (mp[i, k] <= .2) "미숙달" else "판정 보류"))
                    r$stuTab$setTitle(paste0("학생 진단 보고서 (", o$student, "행, ", if (isSeq) "점수 " else "정답 ", sum(Y[i, ], na.rm = TRUE), "/",
                        sum(H[!is.na(unlist(Y[i, ]))]), if (isSeq) "점)" else "문항)"))
                    r$stuTab$setNote("n", "숙달 확률 ≥ .80 숙달, ≤ .20 미숙달, 그 사이는 판정 보류(추가 문항으로 확인)로 표시. 기준은 사용 목적에 맞게 정하세요.")
                    r$stuPlot$setState(list(d = data.frame(att = alab, p = mp[i, ]), row = o$student))
                }
            } else { r$stuTab$setVisible(FALSE); r$stuPlot$setVisible(FALSE) }

            # ---- 저장
            if (isTRUE(o$probOut) && r$probOut$isNotFilled()) {
                r$probOut$set(keys = an, titles = paste0("숙달_", an), descriptions = paste0(alab, " 숙달 확률 (EduIRT 인지진단)"),
                    measureTypes = rep("continuous", K))
                r$probOut$setRowNums(dd$rn)
                for (k in seq_len(K)) r$probOut$setValues(key = an[k], mp[, k])
            }
            if (isTRUE(o$profOut) && r$profOut$isNotFilled()) {
                r$profOut$setRowNums(dd$rn); r$profOut$setValues(factor(mapstr))
            }
            if (isTRUE(o$countOut) && r$countOut$isNotFilled()) {
                r$countOut$setRowNums(dd$rn); r$countOut$setValues(rowSums(as.matrix(map[, an, drop = FALSE])))
            }
        },

        .fitRow = function(tb, key, name, m, n) {
            dev <- as.numeric(stats::deviance(m))
            np <- as.numeric(GDINA::npar(m)[[1]])
            tb$addRow(rowKey = key, values = list(model = name, npar = np, dev = dev, aic = dev + 2 * np, bic = dev + log(n) * np,
                caic = dev + (log(n) + 1) * np, sabic = dev + log((n + 2) / 24) * np))
        },

        .pars = function(m, model, items, Q) {
            o <- self$options
            tb <- self$results$pars
            J <- length(items)
            gsMode <- o$parType == "auto" && all(model %in% c("DINA", "DINO"))
            dis <- GDINA::extract(m, "discrim")
            if (gsMode) {
                gs <- stats::coef(m, "gs")
                tb$addColumn(name = "g", title = "추측 (g)", type = "number")
                tb$addColumn(name = "s", title = "실수 (s)", type = "number")
                tb$addColumn(name = "idi", title = "1 − s − g", type = "number")
                for (j in seq_len(J)) tb$addRow(rowKey = j, values = list(item = items[j], model = model[j],
                    g = gs[j, 1], s = gs[j, 2], idi = 1 - gs[j, 1] - gs[j, 2]))
                tb$setNote("n", paste0("g = 필요한 인지요소를 다 갖지 못했는데 맞힐 확률, s = 다 가졌는데 틀릴 확률. 1 − s − g(문항 판별 지수)가 클수록 숙달·미숙달을 잘 가르는 문항.",
                    if (!is.null(private$.sq)) " 다분 문항의 'k단계' 줄은 k−1점에서 k점으로 넘어가는 단계(순차 모형)." else ""))
                return()
            }
            tb$addColumn(name = "p0", title = "P(인지요소 없음)", type = "number")
            tb$addColumn(name = "p1", title = "P(모두 숙달)", type = "number")
            tb$addColumn(name = "idi", title = "P(1) − P(0)", type = "number")
            tb$addColumn(name = "gdi", title = "GDI", type = "number")
            tb$addColumn(name = "detail", title = if (o$parType == "delta") "δ (효과)" else "잠재 집단별 정답 확률", type = "text")
            isSeq <- !is.null(private$.sq)
            pp <- if (isSeq) GDINA::extract(m, "catprob.parm") else stats::coef(m, "itemprob")
            cp <- if (o$parType == "delta") stats::coef(m, "delta") else pp
            gdi <- dis[, 2]
            if (isSeq) {
                # GDINA 2.9.x의 순차 모형 GDI는 단계 표본 기준이 어긋나는 경우가 있어 사전 비율로 직접 계산: Σ w_l (P_l − P̄)²
                pat <- GDINA::extract(m, "attributepattern"); pri <- as.numeric(GDINA::extract(m, "att.prior"))
                gdi <- vapply(seq_len(J), function(j) {
                    req <- which(Q[j, ] == 1); pj <- pp[[j]]
                    key <- apply(pat[, req, drop = FALSE], 1, paste, collapse = "")
                    w <- tapply(pri, key, sum)[sub("^P\\((.*)\\)$", "\\1", names(pj))]
                    if (anyNA(w)) return(NA_real_)
                    pb <- sum(w * pj); sum(w * (pj - pb)^2)
                }, 0)
            }
            for (j in seq_len(J)) {
                pj <- pp[[j]]; cj <- cp[[j]]
                req <- colnames(Q)[Q[j, ] == 1]
                nmj <- if (o$parType == "delta") names(cj) else sub("^P\\((.*)\\)$", "\\1", names(cj))
                tb$addRow(rowKey = j, values = list(item = items[j], model = model[j], p0 = pj[1], p1 = pj[length(pj)],
                    idi = dis[j, 1], gdi = gdi[j],
                    detail = paste0("[", paste(req, collapse = ""), "] ", paste(paste0(nmj, "=", formatC(as.numeric(cj), format = "f", digits = 2)), collapse = "  "))))
            }
            tb$setNote("n", paste0("잠재 집단 이름은 그 문항이 요구하는 인지요소([ ] 안 순서)의 숙달 여부(예: 10 = 첫째만 숙달). ",
                "P(1) − P(0) = 모두 숙달한 학생과 하나도 없는 학생의 정답 확률 차(판별력). GDI = 정답 확률의 잠재 집단 간 분산(de la Torre & Chiu, 2016).",
                if (o$parType == "delta") " δ: d0 = 절편, d1·d2 = 주효과, d12 = 상호작용(항등 연결)." else "",
                if (isSeq) " 다분 문항의 'k단계' 줄은 k−1점을 받은 학생이 k점으로 넘어갈 확률(순차 모형)." else ""))
        },

        .qval = function(mG, items, Q) {
            o <- self$options
            tb <- self$results$qv
            qv <- try(suppressMessages(GDINA::Qval(mG, method = "PVAF", eps = o$qvalEps)), silent = TRUE)
            if (inherits(qv, "try-error")) { tb$setNote("e", paste0("Q행렬 타당화를 할 수 없습니다: ", .irtErr(qv))); return() }
            S <- as.matrix(qv$sug.Q); PV <- qv$PVAF
            if (ncol(S) == ncol(Q) + 2) S <- S[, -(1:2), drop = FALSE]
            n <- 0
            for (j in seq_along(items)) {
                o1 <- paste(Q[j, ], collapse = ""); s1 <- paste(S[j, ], collapse = "")
                if (o1 == s1) next
                n <- n + 1
                tb$addRow(rowKey = n, values = list(item = items[j], orig = o1,
                    pvafo = if (o1 %in% rownames(PV)) PV[o1, j] else NA, sug = s1, pvafs = if (s1 %in% rownames(PV)) PV[s1, j] else NA))
            }
            tb$setNote("n", paste0("de la Torre & Chiu(2016) PVAF: 그 q벡터가 설명하는 정답 확률 분산의 비율. PVAF ≥ ", o$qvalEps,
                "를 만족하는 가장 단순한 q벡터를 제안. ", if (n == 0) "바꾸라고 제안된 문항이 없습니다. " else paste0(n, "개 문항에 수정 제안. "),
                "제안은 통계적 단서일 뿐이므로 문항 내용·교육과정 전문가 판단으로 확정하세요."))
        },

        .itemModel = function(mG, items, Q) {
            tb <- self$results$imod
            mc <- try(suppressMessages(GDINA::modelcomp(mG)), silent = TRUE)
            if (inherits(mc, "try-error")) { tb$setNote("e", paste0("문항별 모형 선택을 할 수 없습니다: ", .irtErr(mc))); return() }
            ms <- mc$models
            for (k in ms) tb$addColumn(name = k, title = k, type = "number", format = "zto,pvalue", superTitle = "Wald p")
            sel <- mc$selected.model
            pv <- mc$pvalues
            for (j in seq_along(items)) {
                v <- list(item = items[j], sel = if (sum(Q[j, ]) == 1) "(단일 인지요소: 모두 같음)" else as.character(sel$models[j]))
                rn <- if (is.null(private$.sq)) paste("Item", j) else paste0("Item ", private$.sq$it[j], " Cat ", private$.sq$step[j])
                if (!is.null(pv) && rn %in% rownames(pv)) for (k in ms) v[[k]] <- pv[rn, k]
                tb$addRow(rowKey = j, values = v)
            }
            tb$setNote("n", "Ma, Iaconangelo & de la Torre(2016): 포화 G-DINA를 각 축약 모형으로 제약해도 되는지 문항마다 Wald 검정. p > .05인 모형 가운데 p가 가장 큰 것을 선택(Holm 조정), 모두 기각되면 G-DINA 유지. 선택 결과를 '문항별 모형'에 옮겨 다시 추정할 수 있습니다.")
        },

        .compareModels = function(Y, Q, mG) {
            tb <- self$results$mcomp
            devG <- as.numeric(stats::deviance(mG)); npG <- as.numeric(GDINA::npar(mG)[[1]])
            n <- nrow(Y)
            for (i in seq_along(c("GDINA", "DINA", "DINO", "ACDM", "LLM", "RRUM"))) {
                mm <- c("GDINA", "DINA", "DINO", "ACDM", "LLM", "RRUM")[i]
                f <- if (mm == "GDINA") mG else try(private$.fit(Y, Q, mm, "saturated"), silent = TRUE)
                if (inherits(f, "try-error")) { tb$addRow(rowKey = i, values = list(model = mm)); next }
                dev <- as.numeric(stats::deviance(f)); np <- as.numeric(GDINA::npar(f)[[1]])
                v <- list(model = mm, npar = np, ll = -dev / 2, aic = dev + 2 * np, bic = dev + log(n) * np)
                if (mm != "GDINA") { v$x2 <- dev - devG; v$df <- npG - np; v$p <- stats::pchisq(dev - devG, npG - np, lower.tail = FALSE) }
                tb$addRow(rowKey = i, values = v)
            }
            tb$setNote("n", "모든 문항에 같은 모형을 쓸 때의 비교(인지요소 분포는 포화). 축약 모형은 G-DINA에 포함되므로 우도비 검정이 가능. 유의하면 그 축약 모형으로는 부족 — 문항별 모형 선택 결과를 함께 보세요.")
        },

        .dif = function(Y, Q, model, dd, rl = names(Y)) {
            o <- self$options
            tb <- self$results$difTab
            if (is.null(o$group)) { tb$setNote("e", "집단 변수를 넣으세요."); return() }
            g <- self$data[[o$group]][match(dd$rn, rownames(self$data))]
            ok <- !is.na(g)
            if (length(unique(g[ok])) != 2) { tb$setNote("e", "DIF는 두 집단만 비교합니다."); return() }
            gi <- as.integer(factor(g[ok]))
            sq <- private$.sq
            if (!is.null(sq)) {
                # 다분 문항(순차 모형): GDINA 패키지 dif (Wald, 단계마다)
                dm <- try(suppressMessages(suppressWarnings(GDINA::dif(Y[ok, , drop = FALSE], cbind(sq$it, sq$step, Q), group = gi,
                    model = model, sequential = TRUE, method = "wald", p.adjust.methods = "holm"))), silent = TRUE)
                if (inherits(dm, "try-error")) { tb$setNote("e", paste0("DIF를 계산하지 못했습니다: ", .irtErr(dm))); return() }
                ts <- dm$test
                for (j in seq_len(nrow(ts))) tb$addRow(rowKey = j, values = list(item = rl[j], x2 = ts[j, 1], df = ts[j, 2],
                    p = ts[j, 3], ph = ts[j, 4], ua = NA))
                tb$setNote("n", paste0("Hou, de la Torre & Nandakumar(2014)의 Wald 검정을 순차 모형의 단계마다(GDINA 패키지 dif). 두 집단(",
                    paste(levels(factor(g[ok])), collapse = " vs "), ")의 잠재 집단별 단계 통과 확률이 같은지 검정. UA는 순차 모형에서 계산하지 않음."))
                return()
            }
            # CDM 패키지는 R-RUM이 하나라도 있으면 모든 문항의 연결 함수를 바꾸므로 LLM·R-RUM 문항은 G-DINA로 검정
            rule <- ifelse(model %in% c("LLM", "RRUM"), "GDINA", model)
            cm <- try(suppressMessages(suppressWarnings(utils::capture.output(fit <- CDM::gdina(Y[ok, , drop = FALSE], q.matrix = Q, group = gi,
                rule = rule, progress = FALSE)))), silent = TRUE)
            if (inherits(cm, "try-error")) { tb$setNote("e", paste0("다집단 모형을 추정하지 못했습니다: ", .irtErr(cm))); return() }
            dif <- try(suppressMessages(CDM::gdina.dif(fit)), silent = TRUE)
            if (inherits(dif, "try-error")) { tb$setNote("e", .irtErr(dif)); return() }
            ds <- dif$difstats
            for (j in seq_len(nrow(ds))) tb$addRow(rowKey = j, values = list(item = names(Y)[j], x2 = ds$X2[j], df = ds$df[j],
                p = ds$p[j], ph = ds$p.holm[j], ua = ds$UA[j]))
            tb$setNote("n", paste0("Hou, de la Torre & Nandakumar(2014): 두 집단(", paste(levels(factor(g[ok])), collapse = " vs "),
                ")의 잠재 집단별 정답 확률이 같은지 Wald 검정(인지요소 분포는 집단마다 따로 추정). UA = 두 집단 정답 확률 차이의 가중 절댓값 평균(효과크기).",
                if (any(model %in% c("LLM", "RRUM"))) " LLM·R-RUM 문항은 DIF 검정에서 G-DINA로 추정." else ""))
        },

        .plotPrev = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$d
            d$x <- factor(paste0(d$att, ifelse(d$lab == d$att, "", paste0("\n", d$lab))), levels = paste0(d$att, ifelse(d$lab == d$att, "", paste0("\n", d$lab))))
            p <- ggplot2::ggplot(d, ggplot2::aes(x, p)) + ggplot2::geom_col(fill = "#3e6da9", width = .6) +
                ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", p)), vjust = -0.4) +
                ggplot2::coord_cartesian(ylim = c(0, 1.05)) + ggplot2::labs(x = NULL, y = "Mastery proportion") + ggtheme
            print(p)
            TRUE
        },

        .plotItem = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$d
            multi <- isTRUE(s$multi)
            d$g <- factor(d$g, levels = unique(d$g))
            p <- ggplot2::ggplot(d, ggplot2::aes(g, p)) + ggplot2::geom_col(fill = "#6c8ebf", width = .6) +
                ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", p)), vjust = -0.4, size = 3.2) +
                ggplot2::coord_cartesian(ylim = c(0, 1.05)) + ggtheme
            p <- if (multi) p + ggplot2::facet_wrap(~step, scales = "free_x") +
                    ggplot2::labs(x = "Latent group (required attributes of each step)", y = "P(step success)", subtitle = paste("Sequential", s$model))
                else p + ggplot2::labs(x = paste0("Latent group (required: ", s$req, ")"), y = "P(correct)", subtitle = s$model)
            print(p)
            TRUE
        },

        .plotCluster = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$d
            d$att <- factor(d$att, levels = unique(d$att)); d$cl <- factor(d$cl, levels = rev(unique(d$cl)))
            p <- ggplot2::ggplot(d, ggplot2::aes(att, cl, fill = p)) + ggplot2::geom_tile(colour = "white") +
                ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", p)), size = 3.2) + ggtheme +
                ggplot2::scale_fill_gradient(low = "#f4cccc", high = "#9fc5e8", limits = c(0, 1), name = "Mastery") +
                ggplot2::labs(x = NULL, y = NULL)
            print(p)
            TRUE
        },

        .plotStudent = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$d
            d$att <- factor(d$att, levels = rev(d$att))
            d$dec <- ifelse(d$p >= .8, "mastered", ifelse(d$p <= .2, "not mastered", "uncertain"))
            p <- ggplot2::ggplot(d, ggplot2::aes(p, att, fill = dec)) + ggplot2::geom_col(width = .6) +
                ggplot2::geom_vline(xintercept = c(.2, .8), linetype = "dashed", colour = "grey50") + ggtheme +
                ggplot2::scale_fill_manual(values = c(mastered = "#3e6da9", uncertain = "#bfbfbf", `not mastered` = "#cc6666"), name = NULL) +
                ggplot2::coord_cartesian(xlim = c(0, 1)) + ggplot2::labs(x = "Mastery probability", y = NULL, title = paste0("Row ", s$row))
            print(p)
            TRUE
        }
    )
)
