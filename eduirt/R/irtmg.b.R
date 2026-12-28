# 다집단 IRT·DIF — mirt::multipleGroup, DIF(), DRF(), SIBTEST()
irtmgClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "irtmgClass",
    inherit = irtmgBase,
    private = list(
        # 논문용 결과(APA): 본 분석(.run0) 뒤에 표·그림·결과 기술을 만든다 — R/apa.R, R/apa_build.R
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_irtmg(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,

        .init = function() {
            .apaVis(self)
            self$results$instructions$setContent(paste0('<div style="line-height:1.6">',
                '<p><b>EduIRT — 다집단 IRT·DIF</b> (mirt ', utils::packageVersion("mirt"), ')</p><ul>',
                '<li>문항과 집단 변수를 넣으면 집단별 IRT 모형을 추정하고 측정동일성·DIF를 검정합니다.</li>',
                '<li>앵커 문항을 지정하면 그 문항들만 집단 간 같게 묶어 척도를 맞추고 나머지 문항을 검정합니다(add). ',
                '지정하지 않으면 모든 문항을 묶은 모형에서 한 문항씩 풀어 검정합니다(drop).</li>',
                '<li>다차원 모형은 \'모형 syntax\'에 mirt.model 문법으로 씁니다(비우면 일차원).</li></ul></div>'))
        },

        .model = function(X) {
            code <- gsub("\r", "", if (is.null(self$options$code)) "" else self$options$code)
            code <- gsub(";", "\n", code, fixed = TRUE)
            lines <- trimws(sub("#.*$", "", strsplit(code, "\n", fixed = TRUE)[[1]]))
            lines <- lines[nzchar(lines)]
            if (length(lines) == 0) return(list(model = 1L, desc = "일차원", nf = 1))
            m <- try(mirt::mirt.model(paste(lines, collapse = "\n"), itemnames = names(X)), silent = TRUE)
            if (inherits(m, "try-error")) stop("syntax를 해석할 수 없습니다: ", .irtErr(m))
            facs <- setdiff(as.character(m$x[, 1]), .MIRT_KEYWORDS)
            list(model = m, desc = paste0("syntax 모형 ", length(facs), "요인"), nf = length(facs))
        },

        .inv = function(level, items, anchors) {
            switch(level,
                configural = character(0),
                metric = c("slopes", "free_var"),
                scalar = c("slopes", "intercepts", "free_means", "free_var"),
                anchor = {
                    if (length(anchors) == 0) stop("'앵커 문항만 동일' 모형에는 앵커 문항이 필요합니다.")
                    c(anchors, "free_means", "free_var")
                })
        },

        .fitMG = function(X, grp, md, it, inv) {
            args <- c(list(data = X, model = md$model, group = grp, itemtype = it, invariance = inv),
                .irtEstArgs(self$options, unidim = FALSE))
            m <- try(.withMirtMH(suppressMessages(suppressWarnings(do.call(mirt::multipleGroup, args)))), silent = TRUE)
            if (inherits(m, "try-error")) stop("다집단 모형을 추정하지 못했습니다: ", .irtErr(m))
            m
        },

        .run0 = function() {
            o <- self$options
            r <- self$results
            items <- unlist(o$items)
            if (length(items) < 2 || is.null(o$group) || !nzchar(o$group)) return()
            r$instructions$setVisible(FALSE)
            g0 <- self$data[[o$group]]
            ok <- !is.na(g0)
            dd <- .irtX(self$data[ok, , drop = FALSE], items)
            X <- dd$X
            grp <- droplevels(factor(g0[ok][rowSums(!is.na(.numdf(self$data[ok, items, drop = FALSE]))) > 0]))
            if (nlevels(grp) < 2) stop("집단이 두 개 이상이어야 합니다.")
            if (any(table(grp) < 20)) stop("집단마다 20명 이상이 필요합니다.")
            X <- .irtApplyKey(X, o$answerKey)
            anchors <- intersect(unlist(o$anchors), items)
            md <- private$.model(X)
            it <- .irtItemtypes(X, o$itemtype, o$itemtypeSpec)$it
            poly <- any(vapply(X, function(x) length(unique(stats::na.omit(x))) > 2, TRUE))
            G <- levels(grp)

            inv <- private$.inv(o$invariance, items, anchors)
            mod <- private$.fitMG(X, grp, md, it, inv)
            levTitle <- c(configural = "형태 동일", metric = "기울기 동일", scalar = "기울기·절편 동일", anchor = "앵커 문항 동일")

            info <- r$info
            rows <- list(c("자료", paste0("N = ", nrow(X), " (", paste(paste0(G, " ", as.integer(table(grp))), collapse = ", "), "), 문항 ", ncol(X), "개")),
                c("모형", paste0(md$desc, ", ", levTitle[[o$invariance]],
                    if (o$invariance == "anchor") paste0(" (앵커: ", paste(anchors, collapse = ", "), ")") else "")),
                c("문항 모형", paste(unique(mirt::extract.mirt(mod, "itemtype")), collapse = ", ")),
                c("추정", paste0(o$method, ", ", if (isTRUE(mirt::extract.mirt(mod, "converged"))) "수렴함" else "수렴하지 않음")),
                c("기준 집단", paste0(G[1], " (잠재 평균 0·분산 1로 고정)")))
            for (i in seq_along(rows)) info$addRow(rowKey = i, values = list(name = rows[[i]][1], value = rows[[i]][2]))

            # ---- 측정동일성 비교
            if (o$compareInv) {
                fits <- list()
                for (lv in c("configural", "metric", "scalar")) {
                    fits[[lv]] <- if (lv == o$invariance) mod else
                        try(private$.fitMG(X, grp, md, it, private$.inv(lv, items, anchors)), silent = TRUE)
                }
                prev <- NULL
                for (lv in names(fits)) {
                    f <- fits[[lv]]
                    if (inherits(f, "try-error")) { r$inv$addRow(rowKey = lv, values = list(model = levTitle[[lv]])); next }
                    ll <- mirt::extract.mirt(f, "logLik"); np <- mirt::extract.mirt(f, "nest")
                    vals <- list(model = levTitle[[lv]], npar = np, ll = ll, aic = mirt::extract.mirt(f, "AIC"),
                        bic = mirt::extract.mirt(f, "BIC"))
                    if (!is.null(prev)) {
                        x2 <- 2 * (prev$ll - ll); df <- prev$np - np
                        vals <- c(vals, list(x2 = x2, df = df, p = stats::pchisq(x2, df, lower.tail = FALSE)))
                    }
                    r$inv$addRow(rowKey = lv, values = vals)
                    prev <- list(ll = ll, np = np)
                }
                r$inv$setNote("n", "Δχ²는 바로 위 모형(덜 제약된 모형)과의 우도비 검정. 기울기 동일 모형은 잠재 분산, 절편 동일 모형은 잠재 평균·분산을 자유 추정.")
            }

            # ---- 잠재 분포
            cfs <- mirt::coef(mod, simplify = TRUE)
            if (o$latentTab) {
                k <- 0
                for (g in G) {
                    mu <- cfs[[g]]$means; S <- as.matrix(cfs[[g]]$cov)
                    for (f in seq_along(mu)) {
                        k <- k + 1
                        r$latent$addRow(rowKey = k, values = list(group = g, dim = names(mu)[f], mean = mu[f], var = S[f, f]))
                    }
                }
            }

            # ---- 집단별 문항 모수
            if (o$groupParsTab) {
                irt <- o$parType == "irt" && md$nf == 1
                cf <- if (irt) try(mirt::coef(mod, IRTpars = TRUE, simplify = TRUE), silent = TRUE) else NULL
                if (is.null(cf) || inherits(cf, "try-error")) { irt <- FALSE; cf <- cfs }
                cols <- unique(unlist(lapply(G, function(g) colnames(cf[[g]]$items))))
                keep <- vapply(cols, function(p) {
                    v <- unlist(lapply(G, function(g) if (p %in% colnames(cf[[g]]$items)) cf[[g]]$items[, p] else NA))
                    !(p == "g" && all(v[!is.na(v)] == 0)) && !(p == "u" && all(v[!is.na(v)] == 1)) && !all(is.na(v))
                }, TRUE)
                cols <- cols[keep]
                for (p in cols) r$pars$addColumn(name = p, title = p, type = "number")
                k <- 0
                for (j in seq_along(items)) for (g in G) {
                    k <- k + 1
                    m <- cf[[g]]$items
                    vals <- list(group = g, item = items[j])
                    for (p in cols) vals[[p]] <- if (p %in% colnames(m)) m[j, p] else NA
                    r$pars$addRow(rowKey = k, values = vals)
                }
                r$pars$setNote("n", if (irt) "IRT 모수(a = 변별도, b = 난이도/범주 경계, g = 추측도). 각 집단의 θ 척도는 기준 집단 기준."
                                    else "기울기-절편 모수(a1, … = 기울기, d = 절편).")
            }

            # ---- DIF
            flagged <- character()
            if (o$dif) {
                scheme <- if (o$difScheme == "auto") (if (length(anchors) > 0) "add" else "drop") else o$difScheme
                if (grepl("^add", scheme)) {
                    base <- if (length(anchors) > 0) c(anchors, "free_means", "free_var") else character(0)
                    test <- setdiff(items, anchors)
                } else {
                    base <- c(items, "free_means", "free_var")
                    test <- setdiff(items, anchors)
                }
                bm <- try(private$.fitMG(X, grp, md, it, base), silent = TRUE)
                sic <- colnames(cfs[[1]]$items)
                sl <- grep("^a[0-9]+$", sic, value = TRUE)
                ic <- grep("^d[0-9]*$|^c[0-9]+$", sic, value = TRUE)
                wp <- switch(o$difPars, all = c(sl, ic), int = ic, slope = sl)
                res <- if (inherits(bm, "try-error")) bm else
                    try(suppressMessages(suppressWarnings(mirt::DIF(bm, which.par = wp, scheme = scheme,
                        items2test = match(test, items), p.adjust = o$padjust, verbose = FALSE))), silent = TRUE)
                if (inherits(res, "try-error")) {
                    r$dif$setNote("e", paste0("DIF 검정을 할 수 없습니다: ", .irtErr(res)))
                } else {
                    res <- as.data.frame(res)
                    if (!("p" %in% names(res)) && is.list(res)) res <- res[[1]]
                    gcol <- function(nm) if (nm %in% names(res)) as.numeric(res[[nm]]) else rep(NA, nrow(res))
                    rnm <- if ("item" %in% names(res)) as.character(res$item) else rownames(res)
                    padj <- gcol("adj_p")
                    pv <- gcol("p")
                    pp <- ifelse(is.na(padj), pv, padj)
                    for (i in seq_len(nrow(res))) {
                        fl <- !is.na(pp[i]) && pp[i] < .05
                        if (fl) flagged <- c(flagged, rnm[i])
                        r$dif$addRow(rowKey = i, values = list(item = rnm[i], aic = gcol("AIC")[i], sabic = gcol("SABIC")[i],
                            bic = gcol("BIC")[i], x2 = gcol("X2")[i], df = gcol("df")[i], p = pv[i], padj = padj[i],
                            flag = if (fl) "DIF" else ""))
                    }
                    r$dif$setNote("n", paste0("검정 모수: ", paste(wp, collapse = ", "), ". 절차: ", scheme,
                        if (grepl("^add", scheme)) " (앵커 외 문항을 자유 추정한 모형에 해당 문항 제약을 더함)"
                        else " (모든 문항을 묶은 모형에서 해당 문항 제약을 풂)",
                        ". ΔAIC·ΔBIC가 음수이고 p가 작으면 집단 간 모수가 다르다는(DIF) 근거. 판정: ",
                        if (o$padjust != "none") paste0(o$padjust, " 보정 ") else "", "p < .05."))
                    if (length(anchors) > 0) r$dif$setNote("a", paste0("앵커(검정 제외): ", paste(anchors, collapse = ", ")))
                }
            }

            # ---- DRF / DTF (앵커로 척도를 맞추고 나머지 문항은 자유 추정한 모형에서)
            if (o$drf) {
                if (length(G) != 2) {
                    r$drfItem$setNote("e", "DRF는 두 집단일 때만 계산합니다.")
                } else {
                    anc <- if (length(anchors) > 0) anchors else if (o$dif) setdiff(items, flagged) else character(0)
                    if (length(anc) == 0 || length(anc) == length(items)) {
                        r$drfItem$setNote("e", if (o$dif) "DIF 문항이 없어 DRF를 계산하지 않았습니다(모든 문항이 앵커)."
                            else "DRF에는 앵커 문항을 지정하거나 DIF 검정을 함께 켜야 합니다.")
                    } else {
                        dm <- try(private$.fitMG(X, grp, md, it, c(anc, "free_means", "free_var")), silent = TRUE)
                        foc <- match(setdiff(items, anc), items)
                        di <- if (inherits(dm, "try-error")) dm else
                            try(suppressMessages(mirt::DRF(dm, DIF = TRUE, focal_items = foc, verbose = FALSE)), silent = TRUE)
                        if (inherits(di, "try-error")) {
                            r$drfItem$setNote("e", paste0("DRF를 계산할 수 없습니다: ", .irtErr(di)))
                        } else {
                            di <- as.data.frame(di)
                            gc <- function(nm, i) if (nm %in% names(di)) as.numeric(di[[nm]][i]) else NA
                            for (i in seq_len(nrow(di)))
                                r$drfItem$addRow(rowKey = i, values = list(item = as.character(di$item[i]),
                                    sdif = gc("sDIF", i), udif = gc("uDIF", i), ddif = gc("dDIF", i)))
                            r$drfItem$setNote("n", paste0("Chalmers(2018)의 차별 반응 기능. 앵커(",
                                if (length(anchors) > 0) "지정한 앵커" else "DIF로 판정되지 않은 문항",
                                ")로 척도를 맞추고 나머지 문항을 자유 추정한 모형에서 계산. sDIF = 부호 있는 기대 점수 차이(상쇄됨), ",
                                "uDIF = 부호 없는 차이, dDIF = 차이의 제곱 평균의 제곱근. 초점 집단(", G[2],
                                ") 능력 분포 위에서 적분, 단위는 원점수(음수 = 초점 집단에 불리)."))
                            dt <- try(suppressMessages(mirt::DRF(dm, verbose = FALSE)), silent = TRUE)
                            if (!inherits(dt, "try-error")) {
                                dt <- as.data.frame(dt)
                                k <- 0
                                for (nm in intersect(c("sDRF", "uDRF", "dDRF"), names(dt))) {
                                    k <- k + 1
                                    r$drfTest$addRow(rowKey = k, values = list(stat = sub("DRF", "DTF", nm), value = as.numeric(dt[[nm]][1])))
                                }
                                r$drfTest$setNote("n", "검사 전체 기대 총점의 집단 차이(원점수 단위). sDTF는 문항 간 상쇄를 반영한 순 차이.")
                            }
                        }
                    }
                }
            }

            # ---- SIBTEST
            if (o$sibtest) {
                if (length(G) != 2) {
                    r$sib$setNote("e", "SIBTEST는 두 집단일 때만 계산합니다.")
                } else {
                    k <- 0
                    gv <- as.character(grp)
                    for (j in seq_along(items)) {
                        s <- try(suppressMessages(suppressWarnings(mirt::SIBTEST(X, gv, suspect_set = j,
                            focal_name = G[2], na.rm = anyNA(X)))), silent = TRUE)
                        if (inherits(s, "try-error")) next
                        s <- as.data.frame(s)
                        for (q in seq_len(nrow(s))) {
                            k <- k + 1
                            r$sib$addRow(rowKey = k, values = list(item = items[j], type = rownames(s)[q],
                                beta = if ("beta" %in% names(s)) s$beta[q] else NA, x2 = s$X2[q], df = s$df[q], p = s$p[q]))
                        }
                    }
                    r$sib$setNote("n", paste0("Shealy & Stout(1993) SIBTEST(균일 DIF)와 Chalmers(2018) CSIBTEST(비균일 포함). ",
                        "한 문항씩 나머지 문항 총점을 매칭 점수로 사용. β > 0이면 기준 집단(", G[1], ")에 유리."))
                }
            }

            # ---- 그래프
            Th <- .irtGrid(md$nf, 1)
            xs <- Th[, 1]
            # 곡선은 DIF 문항만 집단별로 자유 추정한 부분 동일성 모형에서 그린다.
            # (추정 모형이 기울기·절편 동일이면 모든 문항 곡선이 집단 간 똑같아져 DIF가 보이지 않음)
            pm <- mod
            if ((o$plotGroupTrace || o$plotGroupTcc) && o$dif && length(flagged) > 0 && o$invariance != "configural") {
                anc <- if (length(anchors) > 0) setdiff(anchors, flagged) else setdiff(items, flagged)
                if (length(anc) > 0) {
                    pm2 <- try(private$.fitMG(X, grp, md, it, c(anc, "free_means", "free_var")), silent = TRUE)
                    if (!inherits(pm2, "try-error")) {
                        pm <- pm2
                        r$dif$setNote("p", paste0("집단별 곡선: DIF로 판정된 문항(", paste(flagged, collapse = ", "),
                            ")은 집단마다 따로, 나머지 문항은 앵커로 같게 추정한 부분 동일성 모형에서 그림."))
                    }
                }
            } else if (o$plotGroupTrace && o$invariance %in% c("metric", "scalar") && (!o$dif || o$plotWhich == "all")) {
                r$info$setNote("p", paste0("집단별 곡선은 추정 모형(", levTitle[[o$invariance]],
                    ")에서 그려, 집단 간 같게 묶은 모수는 곡선도 같습니다. DIF를 보려면 DIF 검정을 켜세요."))
            }
            if (o$plotGroupTrace) {
                pit <- if (o$plotWhich == "all" || !o$dif) items else flagged
                for (v in pit) {
                    j <- match(v, items)
                    d <- do.call(rbind, lapply(G, function(g) {
                        ei <- mirt::extract.item(mirt::extract.group(pm, g), j)
                        P <- mirt::probtrace(ei, Th)
                        y <- if (ncol(P) == 2) P[, 2] else mirt::expected.item(ei, Th, min = min(X[[j]], na.rm = TRUE))
                        data.frame(theta = xs, y = y, group = g)
                    }))
                    r$groupTrace$addItem(key = v)
                    r$groupTrace$get(key = v)$setState(list(d = d, prob = length(unique(stats::na.omit(X[[j]]))) <= 2))
                }
                if (length(pit) == 0 && o$dif)
                    r$dif$setNote("g", "DIF로 판정된 문항이 없어 집단별 문항특성곡선을 그리지 않았습니다('모든 문항'으로 바꾸면 그립니다).")
            }
            if (o$plotGroupTcc) {
                d <- do.call(rbind, lapply(G, function(g)
                    data.frame(theta = xs, y = mirt::expected.test(mirt::extract.group(pm, g), Th), group = g)))
                r$groupTcc$setState(list(d = d))
            }
        },

        .plotGroupTrace = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$d
            d$group <- factor(d$group, levels = unique(d$group))
            p <- ggplot2::ggplot(d, ggplot2::aes(theta, y, colour = group, linetype = group)) +
                ggplot2::geom_line(linewidth = 1) + .irtLineScales(nlevels(d$group)) +
                ggplot2::labs(x = expression(theta), y = if (s$prob) "P(X = 1 | θ)" else "Expected item score",
                    colour = "Group", linetype = "Group")
            if (s$prob) p <- p + ggplot2::coord_cartesian(ylim = c(0, 1))
            print(p + ggtheme)
            TRUE
        },

        .plotGroupTcc = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$d
            d$group <- factor(d$group, levels = unique(d$group))
            p <- ggplot2::ggplot(d, ggplot2::aes(theta, y, colour = group, linetype = group)) +
                ggplot2::geom_line(linewidth = 1) + .irtLineScales(nlevels(d$group)) +
                ggplot2::labs(x = expression(theta), y = "Expected total score", colour = "Group", linetype = "Group") + ggtheme
            print(p)
            TRUE
        }
    )
)
