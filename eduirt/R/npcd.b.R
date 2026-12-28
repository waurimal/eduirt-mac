# 비모수 인지진단(소규모 학급·학년) — 계산은 R/npcd_engine.R (.npcFit, .npcItems)
# Q행렬 읽기·위계 해석은 인지진단 모형(cdm.b.R)의 함수를 그대로 쓴다.
npcdClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "npcdClass",
    inherit = npcdBase,
    private = list(
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_npcd(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,
        .parseQ = cdmClass$private_methods$.parseQ,
        .hier = cdmClass$private_methods$.hier,

        .init = function() {
            .apaVis(self)
            self$results$instructions$setContent(paste0('<div style="line-height:1.6">',
                '<p><b>EduIRT — 비모수 인지진단 (소규모 학급·학년)</b></p><ul>',
                '<li>0/1 문항을 넣고 아래 상자에 <b>Q행렬</b>(문항 × 인지요소)을 쓴 뒤 <b>실행</b>을 누르세요. 형식은 인지진단 모형 분석과 같습니다(예: <code>item_01: 1 0 0 0</code>, 첫 줄 <code>인지요소: 분수 개념, 통분, …</code>).</li>',
                '<li>모형을 추정하지 않습니다. 숙달 프로파일마다 Q행렬이 정하는 <b>이상 응답</b>(그 프로파일의 학생이 실수·추측 없이 낼 응답)을 만들고, 학생의 응답과 가장 가까운 프로파일로 분류합니다(Chiu & Douglas, 2013). 그래서 학생이 수십 명이어도 쓸 수 있습니다.</li>',
                '<li><b>NPC 결합형</b>은 필요한 인지요소를 모두 가져야 정답(DINA형), <b>이접형</b>은 하나만 가져도 정답(DINO형), <b>가중 NPC</b>는 문항 정답률로 거리를 가중, <b>G-NPC</b>는 일부만 가진 학생의 정답 경향을 문항마다 자료로 정합니다(Chiu, Sun, & Bian, 2018).</li>',
                '<li>가장 가까운 프로파일이 여럿(동점)이면 그 프로파일들이 엇갈리는 인지요소는 <b>판정 보류</b>로 둡니다. <b>판정 여유</b>는 그 판정을 뒤집으려면 거리가 얼마나 늘어야 하는지(결합형·이접형에서는 바뀌어야 할 응답 수)입니다. 여유가 1이면 응답 하나로 판정이 바뀝니다.</li>',
                '</ul></div>'))
        },

        .run0 = function() {
            o <- self$options; r <- self$results
            items <- unlist(o$items)
            if (length(items) < 2) return()
            dd <- .irtX(self$data, items)
            Y <- .irtApplyKey(dd$X, o$answerKey)
            if (any(vapply(Y, function(v) any(!is.na(v) & !v %in% c(0, 1)), TRUE)))
                stop("비모수 인지진단에는 0/1로 채점된 문항이 필요합니다(선다형 원자료는 정답 키로 채점, 부분 점수 문항은 인지진단 모형 분석의 순차 모형 사용).")
            qq <- tryCatch(private$.parseQ(o$code, items), error = function(e) e)
            if (inherits(qq, "error")) {
                msg <- gsub("&", "&amp;", conditionMessage(qq), fixed = TRUE)
                msg <- gsub("<", "&lt;", gsub(">", "&gt;", msg, fixed = TRUE), fixed = TRUE)
                r$instructions$setContent(paste0('<div style="border:1px solid #e3a2a2;background:#fdf1f1;color:#8a1c1c;',
                    'padding:8px 12px;border-radius:3px;line-height:1.6;margin-bottom:8px"><b>Q행렬을 확인해 주세요.</b><br>', msg, '</div>'))
                r$instructions$setVisible(TRUE)
                return()
            }
            if (is.null(qq)) return()
            r$instructions$setVisible(FALSE)
            Q <- qq$Q; labs <- qq$labs; K <- ncol(Q); J <- length(items); N <- nrow(Y)
            an <- paste0("A", seq_len(K)); colnames(Q) <- an
            alab <- ifelse(nzchar(labs), labs, an)
            if (K > 10) stop("인지요소가 10개를 넘으면(프로파일 ", 2^K, "개) 비모수 분류가 의미 있게 구별하기 어렵습니다. 인지요소를 묶어 주세요.")
            hier <- private$.hier(K, labs)
            Ym <- as.matrix(Y)
            f <- .npcFit(Ym, Q, o$method, hier)
            it <- .npcItems(Ym, f)
            ham <- o$method %in% c("conj", "disj")
            mlab <- c(conj = "NPC 결합형(DINA형 이상 응답, 해밍 거리)", disj = "NPC 이접형(DINO형 이상 응답, 해밍 거리)",
                wconj = "가중 NPC(결합형 이상 응답, 정답률 가중 해밍 거리)", gnpc = "G-NPC(결합형·이접형 이상 응답의 가중 결합, 제곱 거리)")[o$method]

            # ---- 분석 정보
            nUnd <- sum(is.na(f$att))
            rows <- list(c("자료", paste0("N = ", N, ", 문항 ", J, "개, 인지요소 ", K, "개 (숙달 프로파일 ", nrow(f$A), "개",
                    if (length(hier)) ", 위계로 제한" else "", ")", if (anyNA(Ym)) paste0(", 결측 ", sum(is.na(Ym)), "칸 (그 문항을 빼고 거리 계산)") else "")),
                c("방법", paste0(mlab, if (o$method == "gnpc") paste0(", 반복 ", f$iter, "회") else "")),
                c("동점", paste0("가장 가까운 프로파일이 둘 이상인 학생 ", sum(f$nTie > 1), "명 (", round(100 * mean(f$nTie > 1)), "%)")),
                c("판정 보류", paste0(nUnd, "칸 / ", N * K, "칸 (학생 × 인지요소, ", round(100 * nUnd / (N * K), 1), "%)")))
            if (length(hier)) rows[[length(rows) + 1]] <- c("인지요소 위계", paste(vapply(hier, function(h) paste0(an[h[1]], "→", an[h[2]]), ""), collapse = ", "))
            if (N > 300) rows[[length(rows) + 1]] <- c("참고", "학생이 수백 명 이상이면 인지진단 모형 분석(G-DINA 등)으로 분류 정확도와 적합도까지 함께 보는 것이 좋습니다.")
            for (i in seq_along(rows)) r$info$addRow(rowKey = i, values = list(name = rows[[i]][1], value = rows[[i]][2]))

            # ---- Q행렬
            for (k in seq_len(K)) r$qtab$addColumn(name = an[k], title = an[k], type = "integer")
            for (j in seq_len(J)) { v <- list(item = items[j]); for (k in seq_len(K)) v[[an[k]]] <- Q[j, k]; r$qtab$addRow(rowKey = j, values = v) }
            if (any(nzchar(labs))) r$qtab$setNote("n", paste(paste0(an, " = ", alab), collapse = ", "))

            # ---- 인지요소 숙달 인원
            pm <- colMeans(f$att, na.rm = TRUE)
            if (o$prevTab) {
                for (k in seq_len(K)) r$prev$addRow(rowKey = k, values = list(att = an[k], label = alab[k],
                    nm = sum(f$att[, k] %in% 1), nn = sum(f$att[, k] %in% 0), nu = sum(is.na(f$att[, k])),
                    p = if (is.nan(pm[k])) NA else pm[k], mar = stats::median(f$margin[!is.na(f$att[, k]), k], na.rm = TRUE)))
                r$prev$setNote("n", paste0("판정 보류 = 가장 가까운 프로파일들이 이 인지요소에서 엇갈리는 학생. 숙달 비율은 판정된 학생 기준. 판정 여유 = 판정을 뒤집는 가장 가까운 프로파일까지 ",
                    if (ham) "바뀌어야 할 응답 수" else "더 늘어나야 할 거리", "(클수록 확실). 표본 정보(사전 확률)를 쓰지 않으므로 숙달 비율은 학급 기술용입니다."))
            }

            # ---- 프로파일 인원
            if (o$classTab) {
                tb <- table(factor(f$prof, levels = rownames(f$A)))
                ord <- order(-as.integer(tb)); ord <- ord[as.integer(tb)[ord] > 0]
                for (i in seq_along(ord)) { k <- ord[i]; has <- which(f$A[k, ] == 1)
                    r$classes$addRow(rowKey = i, values = list(pattern = rownames(f$A)[k],
                        label = if (length(has) == 0) "(없음)" else paste(alab[has], collapse = ", "), n = as.integer(tb[k]), prop = as.integer(tb[k]) / N)) }
                if (any(f$nTie > 1)) r$classes$addRow(rowKey = "tie", values = list(pattern = "동점", label = "가장 가까운 프로파일이 둘 이상",
                    n = sum(f$nTie > 1), prop = mean(f$nTie > 1)))
                r$classes$setNote("n", paste0("프로파일의 자리는 ", paste(an, collapse = ", "), " 순서(1 = 숙달). 동점 학생은 인지요소별로만 판정(학생별 판정표)."))
            }

            # ---- 문항 점검
            if (o$itemTab) {
                for (j in seq_len(J)) {
                    fl <- character()
                    if (!is.na(it[j, "slip"]) && it[j, "n1"] >= 3 && it[j, "slip"] > .4) fl <- c(fl, "숙달 학생 오답 많음")
                    if (!is.na(it[j, "guess"]) && it[j, "n0"] >= 3 && it[j, "guess"] > .4) fl <- c(fl, "미숙달 학생 정답 많음")
                    if (it[j, "n1"] < 3 || it[j, "n0"] < 3) fl <- c(fl, "한쪽 학생이 3명 미만")
                    r$itemTab$addRow(rowKey = j, values = list(item = items[j], req = paste(alab[Q[j, ] == 1], collapse = ", "), p = it[j, "p"],
                        n1 = it[j, "n1"], slip = it[j, "slip"], n0 = it[j, "n0"], guess = it[j, "guess"], agree = it[j, "agree"],
                        flag = if (length(fl)) paste(fl, collapse = "; ") else ""))
                }
                r$itemTab$setNote("n", paste0("분류된 프로파일로 보아 그 문항의 필요한 인지요소를 모두 가진 학생(숙달)과 아닌 학생(미숙달)을 나누었습니다(결합형 기준). ",
                    "숙달 학생 오답률은 DINA의 실수, 미숙달 학생 정답률은 추측에 해당합니다. .4를 넘으면 Q행렬 지정이나 문항 내용을 점검하세요(학생이 적으므로 기준은 참고용)."))
            }

            # ---- 학생별 판정표
            dec <- function(i, k) if (is.na(f$att[i, k])) "보류" else paste0(if (f$att[i, k] == 1) "숙달" else "미숙달",
                " (", format(round(f$margin[i, k], if (ham) 0 else 2), nsmall = if (ham) 0 else 2), ")")
            if (o$stuList) {
                for (k in seq_len(K)) r$stuList$addColumn(name = an[k], title = alab[k], type = "text")
                tot <- rowSums(Ym, na.rm = TRUE)
                for (i in seq_len(N)) {
                    v <- list(row = dd$rn[i], total = tot[i], prof = if (is.na(f$prof[i])) "동점" else f$prof[i], ties = f$nTie[i])
                    for (k in seq_len(K)) v[[an[k]]] <- dec(i, k)
                    r$stuList$addRow(rowKey = i, values = v)
                }
                r$stuList$setNote("n", paste0("괄호 = 판정 여유(", if (ham) "판정을 뒤집으려면 바뀌어야 할 응답 수" else "판정을 뒤집는 프로파일까지 더 늘어나야 할 거리",
                    "). 여유가 작으면(예: 1) 짧은 추가 문항이나 관찰로 확인하세요."))
            }

            if (o$plotPrev) r$prevPlot$setState(list(d = data.frame(att = rep(alab, 3), st = rep(c("mastered", "not mastered", "undecided"), each = K),
                n = c(colSums(f$att == 1, na.rm = TRUE), colSums(f$att == 0, na.rm = TRUE), colSums(is.na(f$att))))))

            # ---- 학급 지도
            if (o$plotCluster) {
                if (is.null(o$cluster)) r$clusterTab$setNote("e", "학급 변수를 넣으세요.")
                else {
                    cl <- as.character(self$data[[o$cluster]][match(dd$rn, rownames(self$data))])
                    for (k in seq_len(K)) r$clusterTab$addColumn(name = an[k], title = alab[k], type = "number")
                    r$clusterTab$addColumn(name = "und", title = "보류 칸", type = "integer")
                    lv <- sort(unique(stats::na.omit(cl)))
                    agg <- t(vapply(lv, function(l) colMeans(f$att[cl %in% l, , drop = FALSE], na.rm = TRUE), numeric(K)))
                    if (K == 1) agg <- t(agg)
                    for (i in seq_along(lv)) {
                        v <- list(cl = lv[i], n = sum(cl %in% lv[i]), und = sum(is.na(f$att[cl %in% lv[i], ])))
                        for (k in seq_len(K)) v[[an[k]]] <- agg[i, k]
                        r$clusterTab$addRow(rowKey = i, values = v)
                    }
                    r$clusterTab$setNote("n", "학급 학생들의 인지요소별 숙달 비율(판정 보류 제외). 낮은 칸이 그 학급에서 보충 지도가 필요한 인지요소.")
                    r$clusterPlot$setState(list(d = data.frame(cl = rep(lv, K), att = rep(alab, each = length(lv)), p = as.vector(agg))))
                }
            }

            # ---- 학생 진단 보고서
            if (o$student > 0) {
                i <- match(as.character(o$student), dd$rn)
                if (is.na(i)) r$stuTab$setNote("e", paste0(o$student, "행은 분석에 들어간 사례가 아닙니다(행 번호 확인)."))
                else {
                    for (k in seq_len(K)) r$stuTab$addRow(rowKey = k, values = list(att = an[k], label = alab[k],
                        dec = if (is.na(f$att[i, k])) "더 확인 필요" else if (f$att[i, k] == 1) "숙달" else "미숙달",
                        mar = if (is.na(f$att[i, k])) 0 else f$margin[i, k]))
                    r$stuTab$setTitle(paste0("학생 진단 보고서 (", o$student, "행, 정답 ", sum(Ym[i, ], na.rm = TRUE), "/", sum(!is.na(Ym[i, ])), "문항",
                        if (f$nTie[i] > 1) paste0(", 동점 프로파일 ", f$nTie[i], "개") else paste0(", 프로파일 ", f$prof[i]), ")"))
                    r$stuTab$setNote("n", paste0("판정 여유가 1 이하이거나 '더 확인 필요'인 인지요소는 짧은 추가 문항이나 관찰로 확인하세요."))
                }
            } else r$stuTab$setVisible(FALSE)

            # ---- 저장
            if (isTRUE(o$profOut) && r$profOut$isNotFilled()) {
                r$profOut$setRowNums(dd$rn); r$profOut$setValues(factor(ifelse(is.na(f$prof), "동점", f$prof)))
            }
            if (isTRUE(o$attOut) && r$attOut$isNotFilled()) {
                r$attOut$set(keys = an, titles = paste0("판정_", an), descriptions = paste0(alab, " 판정 (1 숙달, 0 미숙달, 빈칸 보류; EduIRT 비모수 인지진단)"),
                    measureTypes = rep("nominal", K))
                r$attOut$setRowNums(dd$rn)
                for (k in seq_len(K)) r$attOut$setValues(key = an[k], factor(f$att[, k], levels = c(0, 1)))
            }
        },

        .plotPrev = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$d
            d$att <- factor(d$att, levels = rev(unique(d$att)))
            d$st <- factor(d$st, levels = c("not mastered", "undecided", "mastered"))
            p <- ggplot2::ggplot(d, ggplot2::aes(n, att, fill = st)) + ggplot2::geom_col(width = .6) +
                ggplot2::scale_fill_manual(values = c(mastered = "#3e6da9", undecided = "#bfbfbf", `not mastered` = "#cc6666"), name = NULL,
                    breaks = c("mastered", "undecided", "not mastered")) +
                ggplot2::labs(x = "Number of students", y = NULL, fill = NULL) + ggtheme + ggplot2::theme(legend.title = ggplot2::element_blank())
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
        }
    )
)
