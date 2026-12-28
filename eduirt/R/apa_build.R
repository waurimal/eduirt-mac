# 논문용 결과 (APA) — 분석별 빌더. 각 분석의 결과 표(asDF)와 그래프 state에서 값을 꺼내 표·그림·문단을 만든다.
# 각 함수는 cn(번호 카운터), r(self$results), o(self$options)를 받아 list(tabs, figs, paras, refs)를 돌려준다.

.apaOut <- function(tabs = character(), figs = list(), paras = character(), refs = character())
    list(tabs = Filter(Negate(is.null), tabs), figs = Filter(Negate(is.null), figs), paras = paras, refs = refs)

# 보고 순서 문구: c("가", "나", "다") → "가, 나, 다의 순서로 정리하였다." / seq = FALSE → "가, 나, 다" (뒤에 조사를 붙여 씀)
.apaSeq <- function(x, seq = TRUE) {
    x <- x[nzchar(x)]
    if (!seq) return(paste(x, collapse = ", "))
    if (length(x) == 1) return(paste0(.apaJ(x, "을", "를"), " 정리하였다."))
    paste0(paste(x, collapse = ", "), "의 순서로 정리하였다.")
}

# 표 번호 범위 문구: 이번에 만든 표가 몇 번인지
.apaTabNo <- function(cn, k = 0) paste0("표 ", cn$t - k)

# ================================================================ 다집단 IRT·DIF
.apaBuild_irtmg <- function(cn, r, o) {
    tabs <- list(); paras <- character(); refs <- "mirt"; figs <- list()
    dat <- .apaInfo(r$info, "자료"); mdl <- .apaInfo(r$info, "모형")
    if (is.na(dat)) return(.apaOut())
    paras <- c(paras, paste0("집단 간 측정동일성과 차별기능문항(DIF)을 다집단 IRT 모형으로 분석하였다. 자료는 ", .apaEsc(dat),
        "이며, 추정 모형은 ", .apaEsc(mdl), "이다. 모수는 R의 mirt 패키지(Chalmers, 2012)로 추정하였고, 기준 집단의 잠재 분포를 평균 0, 분산 1로 고정하여 척도를 정하였다."))
    inv <- .apaDF(r$inv)
    if (!is.null(inv) && any(!is.na(inv$ll))) {
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$inv, "측정동일성 모형 비교",
            note = "Δχ²는 바로 위의 덜 제약된 모형과 비교한 우도비 검정이다.", header = list(x2 = "Δχ²", df = "Δ<i>df</i>"))
        s <- character()
        for (i in seq_len(nrow(inv))) if (!is.na(inv$x2[i]))
            s <- c(s, paste0(.apaEsc(inv$model[i - 1]), " 모형 대비 ", .apaEsc(inv$model[i]), " 모형은 Δχ²(", .apaI(inv$df[i]), ") = ",
                .apaN(inv$x2[i]), ", ", .apaPtxt(inv$p[i]), "로 ", if (!is.na(inv$p[i]) && inv$p[i] < .05) "적합도가 유의하게 나빠졌다" else "적합도 차이가 유의하지 않았다"))
        bb <- inv$model[which.min(inv$bic)]
        paras <- c(paras, paste0("측정동일성 모형을 비교한 결과(", .apaTabNo(cn), "), ", paste(s, collapse = "; "), ". BIC는 ", .apaEsc(bb), " 모형에서 가장 작았다."))
    }
    lat <- .apaDF(r$latent)
    if (!is.null(lat)) {
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$latent, "집단별 잠재 분포", note = "첫 집단은 기준 집단이다(평균 0, 분산 1 고정).",
            header = list(dim = "차원", mean = "평균", var = "분산"))
        foc <- lat[-1, , drop = FALSE]
        if (nrow(foc) > 0) paras <- c(paras, paste0("기준 집단에 비해 ", paste0(.apaEsc(foc$group), " 집단의 잠재 평균은 ", .apaN(foc$mean), ", 분산은 ", .apaN(foc$var), collapse = "; "),
            "였다(", .apaTabNo(cn), "). 이 차이는 문항이 아닌 집단의 능력 차이(임팩트)로 해석된다."))
    }
    dif <- .apaDF(r$dif)
    if (!is.null(dif)) {
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$dif, "우도비 DIF 검정 결과", drop = c("aic", "sabic", "flag"),
            header = list(x2 = "χ²", padj = "보정 <i>p</i>"),
            note = paste0(if (o$padjust != "none") paste0("보정 <i>p</i>는 ", o$padjust, " 방법으로 다중비교를 보정한 값이다. ") else "", "BIC가 음수이면 DIF가 있는 모형이 더 낫다는 뜻이다."))
        fl <- as.character(dif$item[dif$flag %in% "DIF"])
        paras <- c(paras, paste0("문항별로 집단 간 모수 동일 제약을 풀어 우도비 검정을 한 결과(", .apaTabNo(cn), "), ",
            if (length(fl) == 0) "유의한 DIF를 보인 문항은 없었다." else paste0(.apaList(fl), "의 ", length(fl), "개 문항에서 유의한 DIF가 나타났다. 이 문항들은 내용 전문가 검토로 DIF의 원인(문항 표현, 소재의 친숙성 등)을 확인해야 한다.")))
    }
    sib <- .apaDF(r$sib)
    if (!is.null(sib)) {
        refs <- c(refs, "sibtest")
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$sib, "SIBTEST 결과", header = list(type = "검정", beta = "β", x2 = "χ²"),
            note = "SIB = 균일 DIF(Shealy &amp; Stout, 1993), CSIB = 비균일 DIF를 포함한 검정.")
        sg <- unique(as.character(sib$item[!is.na(sib$p) & sib$p < .05]))
        paras <- c(paras, paste0("비모수적 방법인 SIBTEST(Shealy &amp; Stout, 1993)로 교차 확인한 결과, ",
            if (length(sg) == 0) "유의수준 .05에서 DIF가 나타난 문항은 없었다." else paste0(.apaList(sg), "에서 유의한 차이가 나타났다(", .apaTabNo(cn), ").")))
    }
    drf <- .apaDF(r$drfItem)
    if (!is.null(drf)) {
        refs <- c(refs, "chalmers2018")
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$drfItem, "문항별 차별 반응 기능(DRF) 효과크기",
            header = list(sdif = "sDIF", udif = "uDIF", ddif = "dDIF"), note = "Chalmers(2018)의 효과크기로, 기대 문항 점수의 집단 차이를 원점수 단위로 나타낸다.")
        refs <- c(refs, "meade")
        k <- which.max(abs(drf$sdif))
        dtf <- .apaDF(r$drfTest)
        sd <- if (!is.null(dtf)) dtf$value[grepl("^sDTF", as.character(dtf$stat))][1] else NA
        paras <- c(paras, paste0("DIF는 통계적 유의성만으로 판단하면 표본이 클 때 실제로는 작은 차이도 유의해지므로, 효과크기를 함께 보고하였다(Meade, 2010). ",
            "기대 문항 점수의 부호 있는 집단 차이 sDIF(Chalmers, 2018)는 ", .apaEsc(as.character(drf$item[k])), "에서 가장 컸고(sDIF = ", .apaN(drf$sdif[k], 3), ", ", .apaTabNo(cn), "), ",
            if (!is.na(sd)) paste0("검사 전체의 순 차이 sDTF는 ", .apaN(sd, 3), "점(원점수 단위)이었다. 이 값이 점수 사용 목적에 비추어 무시할 만한지 판단해 보고한다.") else "효과크기가 큰 문항부터 내용을 검토한다."))
    }
    st <- .apaImgState(r$groupTcc)
    if (!is.null(st)) figs[[1]] <- .apaFigState(".plotGroupTcc", st, cn$fig(), "집단별 검사특성곡선")
    keys <- try(r$groupTrace$itemKeys, silent = TRUE)
    if (!inherits(keys, "try-error") && length(keys) > 0) {
        st <- .apaImgState(r$groupTrace$get(key = keys[[1]]))
        if (!is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plotGroupTrace", st, cn$fig(), paste0("집단별 문항특성곡선: ", .apaEsc(keys[[1]])))
    }
    .apaOut(tabs, figs, paras, refs)
}

# ================================================================ 연계화·동등화
.apaBuild_irtlink <- function(cn, r, o) {
    tabs <- list(); paras <- character(); refs <- c("mirt", "kolenBrennan"); figs <- list()
    d <- .apaDF(r$info)
    if (is.null(d)) return(.apaOut())
    # info 값 "1: 600명, 문항 25개" → 검사지 이름·인원·문항 수
    fm <- function(nm) {
        v <- d$value[d$name == nm][1]
        if (is.na(v)) return(NULL)
        list(f = sub("^(.*?): .*$", "\\1", v), n = sub("^.*: ([0-9]+)명.*$", "\\1", v), j = sub("^.*문항 ([0-9]+)개.*$", "\\1", v))
    }
    fr <- fm("기준 검사지"); fw <- fm("새 검사지")
    na0 <- sub("^([0-9]+)개.*$", "\\1", d$value[grepl("^공통", d$name)][1])
    paras <- c(paras, paste0("두 검사지를 공통 문항 비동등 집단(NEAT) 설계로 연계하였다(Kolen &amp; Brennan, 2014). ",
        if (!is.null(fr) && !is.null(fw)) paste0("기준 검사지(", .apaEsc(fr$f), ")는 ", fr$n, "명이 ", fr$j, "문항에, 새 검사지(", .apaEsc(fw$f), ")는 ", fw$n, "명이 ", fw$j,
            "문항에 응답하였고", if (!is.na(na0)) paste0(", 두 검사지에 공통 문항 ", na0, "개가 있었다.") else "였다.") else "",
        if (any(d$name == "동시 추정")) " 동시 추정에서는 문항 모수를 두 집단에 같게 두고 새 검사지 집단의 잠재 평균과 분산을 자유롭게 추정하였다." else ""))
    na <- suppressWarnings(as.numeric(sub("^[^0-9]*([0-9]+)개.*$", "\\1", d$value[grepl("^공통", d$name)][1])))
    nn <- suppressWarnings(as.numeric(sub("^.*문항 ([0-9]+)개.*$", "\\1", d$value[grepl("^새", d$name)][1])))
    if (!is.na(na) && !is.na(nn) && nn > 0)
        paras <- c(paras, paste0("공통 문항은 새 검사지 문항의 ", round(100 * na / nn), "%로, 공통 문항이 검사 길이의 20% 이상이고 내용과 통계적 특성이 전체 검사의 축소판이 되도록 구성하라는 권고(Kolen &amp; Brennan, 2014)를 ",
            if (na / nn >= .2) "충족하였다." else "충족하지 못하였으므로 연계화 오차가 커질 수 있다.", " 공통 문항의 모수가 두 시행 사이에 표류하지 않았는지는 분리 추정한 공통 문항 모수를 비교해 확인한다."))
    cc <- .apaDF(r$conc)
    if (!is.null(cc)) {
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$conc, "동시 추정에 따른 검사지 집단의 잠재 분포", header = list(form = "검사지", mean = "평균", sd = "표준편차"),
            note = "기준 검사지 집단을 평균 0, 표준편차 1로 고정하였다.")
        paras <- c(paras, paste0("모든 문항을 한 번에 추정하는 동시 추정 결과, 새 검사지 집단의 잠재 평균은 ", .apaN(cc$mean[nrow(cc)]),
            ", 표준편차는 ", .apaN(cc$sd[nrow(cc)]), "로 기준 집단과 차이가 있었다(", .apaTabNo(cn), ")."))
    }
    k <- .apaDF(r$consts)
    if (!is.null(k)) {
        refs <- c(refs, "stockingLord")
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$consts, "척도 연계화 상수", header = list(method = "방법"),
            note = "새 검사지의 θ를 기준 척도로 옮기는 변환 θ* = <i>A</i>θ + <i>B</i>의 상수이다.")
        sl <- grep("Stocking", k$method)
        j <- if (length(sl) > 0) sl[1] else nrow(k)
        paras <- c(paras, paste0("분리 추정 후 공통 문항으로 척도 연계화 상수를 구하였다(", .apaTabNo(cn), "). ", .apaEsc(k$method[j]),
            if (length(sl) > 0) "(Stocking &amp; Lord, 1983)" else "", " 방법의 상수는 <i>A</i> = ", .apaN(k$A[j], 3), ", <i>B</i> = ", .apaN(k$B[j], 3),
            "였으며, 방법 간 <i>A</i>는 ", .apaRange(k$A, 3), ", <i>B</i>는 ", .apaRange(k$B, 3), " 범위였다."))
    }
    if (!is.null(.apaDF(r$anch)))
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$anch, "공통 문항의 모수 추정값", note = "기준 = 기준 검사지, 새 검사지 = 새 검사지(분리 추정), 새 → 기준 (SL) = Stocking-Lord 변환으로 기준 척도에 옮긴 새 검사지 모수.")
    eq <- .apaDF(r$eqtab)
    if (!is.null(eq)) {
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$eqtab, "새 검사지 점수의 동등화 결과", header = list(x = "새 검사지 점수", theta = "θ", y = "진점수 동등화", fx = "빈도", yo = "관찰점수 동등화"),
            maxRows = 80)
        ok <- !is.na(eq$y)
        df <- if (any(ok)) eq$y[ok] - eq$x[ok] else NA
        paras <- c(paras, paste0("IRT 진점수 동등화", if (any(!is.na(eq$yo))) "와 관찰점수 동등화" else "", " 결과는 ", .apaTabNo(cn), "와 같다.",
            if (any(ok)) paste0(" 새 검사지 점수를 기준 검사지 척도로 옮기면 점수가 평균 ", .apaN(mean(df)), "점(", .apaRange(df), ") 달라져, 새 검사지가 ",
                if (mean(df) > 0) "더 어려웠음" else "더 쉬웠음", "을 보여 준다.") else ""))
    }
    if (!is.null(.apaDF(r$dist)))
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$dist, "동등화 전후 점수 분포의 적률", header = list(score = "점수", mean = "평균", sd = "표준편차", skew = "왜도", kurt = "첨도"))
    st <- .apaImgState(r$tccPlot); if (!is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plotTcc", st, cn$fig(), "두 검사지의 검사특성곡선(기준 척도)")
    st <- .apaImgState(r$eqPlot); if (!is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plotEq", st, cn$fig(), "동등화 함수")
    .apaOut(tabs, figs, paras, refs)
}

# ================================================================ 설명적 IRT
.apaBuild_irtexpl <- function(cn, r, o) {
    tabs <- list(); paras <- character(); refs <- "mirt"; figs <- list()
    cf <- .apaDF(r$coef)
    if (is.null(cf)) return(.apaOut())
    mt <- o$modelType
    ttl <- switch(mt, lr = "잠재 회귀 모형의 회귀계수", lltm = "LLTM의 문항 특성 효과", ml = "다층 Rasch 모형의 고정효과")
    tabs[[length(tabs) + 1]] <- .apaTab(cn, r$coef, ttl, header = list(term = "항", est = "<i>B</i>", se = "<i>SE</i>", z = "<i>z</i>"),
        note = switch(mt, lr = "능력(θ)을 종속변수로 한 회귀계수이며, θ의 잔차 분산은 1로 고정하였다.",
            lltm = "양수이면 해당 문항 특성이 문항을 쉽게(절편이 커지게), 음수이면 어렵게 만든다는 뜻이다(mirt의 절편 모수화).",
            ml = "다층 Rasch 모형(mixedmirt)의 고정효과이다."))
    cf <- cf[!grepl("절편|Intercept", cf$term), , drop = FALSE]
    sig <- cf[!is.na(cf$p) & cf$p < .05, , drop = FALSE]
    eff <- paste0(.apaEsc(cf$term), "의 효과 <i>B</i> = ", .apaN(cf$est, 3), ", <i>SE</i> = ", .apaN(cf$se, 3), ", ", vapply(cf$p, .apaPtxt, ""), collapse = "; ")
    paras <- c(paras, paste0(switch(mt,
        lr = "학생 특성이 능력에 미치는 효과를 설명적 IRT(De Boeck &amp; Wilson, 2004)의 잠재 회귀 모형으로 추정하였다. 공변인 효과를 측정오차가 반영된 능력에 대해 직접 추정하므로, 능력 추정값을 먼저 구해 회귀분석하는 2단계 방식보다 효과가 덜 감쇠된다. ",
        lltm = paste0("문항 난이도를 문항 특성으로 설명하는 선형 로지스틱 검사 모형(LLTM; Fischer, 1973)을 설명적 IRT(De Boeck &amp; Wilson, 2004)의 틀에서 적용하였다. "),
        ml = "학생이 학급에 속한 구조를 반영해 학급 무선 절편을 둔 다층 Rasch 모형(Kamata, 2001)을 적용하였다. "),
        "추정 결과(", .apaTabNo(cn), "), ", eff, "였다. 유의수준 .05에서 ", if (nrow(sig) == 0) "유의한 효과는 없었다." else paste0(.apaList(.apaEsc(sig$term)), "의 효과가 유의하였다.")))
    refs <- c(refs, if (mt == "ml") "kamata" else "deBoeck")
    if (mt == "lltm") refs <- c(refs, "lltm")
    rd <- .apaDF(r$rand)
    if (!is.null(rd)) {
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$rand, "무선 효과", header = list(term = "효과", var = "분산", lo = "95% 하한", hi = "95% 상한"))
        v <- rd$var[1]; w <- if (nrow(rd) >= 2) rd$var[2] else NA
        if (is.finite(v) && is.finite(w)) paras <- c(paras, paste0("학급 무선 절편의 분산은 ", .apaN(v, 3), ", 학생 개인 능력의 분산은 ", .apaN(w, 3),
            "이었으며, ", if (nrow(cf) > 0) "공변인을 통제한 뒤 남은 " else "", "능력 분산 가운데 학급 사이에 있는 비율인 급내상관(ICC)은 ", .apaN(v / (v + w), 2, FALSE), "였다(", .apaTabNo(cn), "). 즉 능력 차이의 약 ",
            round(100 * v / (v + w)), "%가 학급 간 차이에서 비롯되었다."))
    }
    cp <- .apaDF(r$comp)
    if (!is.null(cp)) {
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$comp, "기저 모형과의 비교", header = list(model = "모형", x2 = "χ²"))
        k <- which(!is.na(cp$x2))[1]
        if (!is.na(k)) paras <- c(paras, paste0("기저 모형과 비교한 우도비 검정은 χ²(", .apaI(cp$df[k]), ") = ", .apaN(cp$x2[k]), ", ", .apaPtxt(cp$p[k]),
            "였다(", .apaTabNo(cn), "). AIC는 ", .apaEsc(cp$model[which.min(cp$aic)]), ", BIC는 ", .apaEsc(cp$model[which.min(cp$bic)]), " 모형에서 더 작았다.",
            if (mt == "lltm") " LLTM은 Rasch 모형보다 제약이 강하므로 검정이 유의하면 문항 특성만으로는 난이도를 완전히 설명하지 못한다는 뜻이다." else ""))
    }
    st <- .apaImgState(r$lltmPlot); if (!is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plotLltm", st, cn$fig(), "Rasch 난이도와 LLTM 예측 난이도")
    st <- .apaImgState(r$lrPlot); if (!is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plotLr", st, cn$fig(), "공변인 효과와 95% 신뢰구간")
    .apaOut(tabs, figs, paras, refs)
}

# ================================================================ 혼합 IRT
.apaBuild_irtmix <- function(cn, r, o) {
    tabs <- list(); paras <- character(); refs <- c("mirt", "rost"); figs <- list()
    cl <- .apaDF(r$classes)
    if (is.null(cl)) return(.apaOut())
    kc <- .apaDF(r$kcomp)
    if (!is.null(kc)) {
        refs <- c(refs, "nylund")
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$kcomp, "잠재 집단 수에 따른 모형 적합도", header = list(k = "집단 수", entropy = "엔트로피"),
            fmt = list(entropy = .apaF3), note = "엔트로피는 1에 가까울수록 분류가 명확하다.")
        kb <- kc$k[which.min(kc$bic)]
        paras <- c(paras, paste0("잠재 집단 수를 1개부터 ", max(kc$k), "개까지 늘려 가며 혼합 IRT 모형(Rost, 1990)을 추정하였다(", .apaTabNo(cn), "). BIC는 ",
            kb, "개 집단 모형에서 가장 작았으며, 정보 기준 가운데 BIC가 집단 수를 비교적 잘 찾는다는 모의실험 결과(Nylund 외, 2007)를 따라 이를 기준으로 삼을 수 있다.",
            if (any(!is.na(kc$entropy))) paste0(" 해당 모형의 엔트로피는 ", .apaF3(kc$entropy[which.min(kc$bic)]), "였다.") else ""))
    }
    tabs[[length(tabs) + 1]] <- .apaTab(cn, r$classes, "잠재 집단의 비율과 분류", header = list(cls = "잠재 집단", pi = "추정 비율", n = "배정 인원", pct = "배정 %", post = "평균 소속 확률"),
        fmt = list(pi = .apaF2z, post = .apaF2z))
    paras <- c(paras, paste0("최종 모형에서 잠재 집단의 비율은 ", paste0(.apaEsc(cl$cls), " ", .apaN(cl$pi * 100, 1), "%", collapse = ", "),
        "였고, 각 집단에 배정된 학생의 평균 소속 확률은 ", .apaRange(cl$post, 2, FALSE), "였다(", .apaTabNo(cn), "). 집단마다 문항 모수가 다르므로, 집단별 난이도 프로파일을 비교해 집단의 성격(예: 풀이 전략의 차이)을 해석한다. ",
        "혼합 IRT 적용 연구를 검토한 Sen과 Cohen(2019)이 지적하듯, 집단 수의 결정 근거(정보 기준과 분류의 명확성), 집단의 크기, 집단별 문항 모수의 차이와 그 실질적 의미를 함께 보고해야 한다. 집단이 작거나 소속 확률이 낮으면 집단 해석을 유보한다."))
    refs <- c(refs, "senCohen")
    st <- .apaImgState(r$profile); if (!is.null(st)) figs[[1]] <- .apaFigState(".plotProfile", st, cn$fig(), "잠재 집단별 문항 난이도 프로파일")
    .apaOut(tabs, figs, paras, refs)
}

# ================================================================ CAT 시뮬레이션
.apaBuild_irtcat <- function(cn, r, o) {
    tabs <- list(); paras <- character(); refs <- c("mirt", "weiss"); figs <- list()
    sm <- .apaDF(r$summ)
    if (is.null(sm)) return(.apaOut())
    bank <- .apaDF(r$bank)
    tabs[[length(tabs) + 1]] <- .apaTab(cn, r$summ, "컴퓨터화 적응검사 모의실험 결과", header = list(name = "지표", cat = "CAT", fixed = "무선 고정형", full = "전체 문항"),
        note = "무선 고정형은 CAT와 같은 길이의 문항을 무선으로 뽑은 고정형 검사이다.")
    row <- function(pat) { k <- grep(pat, sm$name)[1]; if (is.na(k)) NULL else sm[k, ] }
    ln <- row("문항 수|길이"); rm <- row("RMSE"); cr <- row("상관")
    paras <- c(paras, paste0("문제은행(", if (!is.null(bank)) paste0(.apaEsc(bank$value[1]), "문항, ", .apaEsc(bank$value[2]), " 자료로 보정") else "",
        ")으로 컴퓨터화 적응검사(CAT; Weiss &amp; Kingsbury, 1984)를 ", o$nsim, "명에게 모의 실시하였다. 문항 선택은 ", o$select, ", 능력 추정은 ", o$estimator,
        ", 종료 규칙은 SE ", o$seStop, " 이하 또는 최대 ", o$maxItems, "문항이었다.",
        if (!is.null(ln)) paste0(" CAT의 평균 검사 길이는 ", .apaN(ln$cat, 1), "문항이었고") else "",
        if (!is.null(rm)) paste0(", 참 능력과의 RMSE는 CAT ", .apaN(rm$cat, 3), ", 같은 길이의 무선 고정형 ", .apaN(rm$fixed, 3), ", 전체 문항 ", .apaN(rm$full, 3), "였다") else "",
        if (!is.null(cr)) paste0(". 참 능력과 추정 능력의 상관은 CAT ", .apaN(cr$cat, 3, FALSE), ", 무선 고정형 ", .apaIda(.apaN(cr$fixed, 3, FALSE))) else "",
        "(", .apaTabNo(cn), ")."))
    refs <- c(refs, "thompsonWeiss")
    paras <- c(paras, paste0("CAT를 실제로 운영하기 전에 문제은행, 문항 선택, 능력 추정, 종료 규칙을 모의 실험으로 평가하는 절차(Thompson &amp; Weiss, 2011)를 따라, 측정 정밀도(RMSE·상관)와 효율(평균 검사 길이)을 같은 길이의 고정형 검사와 비교하였다.",
        if (!is.null(rm) && is.finite(rm$cat) && is.finite(rm$fixed)) paste0(" CAT는 같은 문항 수로 RMSE를 ", round(100 * (1 - rm$cat / rm$fixed)), "% 줄였다.") else ""))
    if (!is.null(.apaDF(r$cond))) {
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$cond, "능력 구간별 CAT 결과", header = list(bin = "참 능력 구간", len = "평균 길이", bias = "편향", rmse = "RMSE", se = "평균 SE"))
        cd <- .apaDF(r$cond)
        paras <- c(paras, paste0("능력 구간별로 보면 평균 검사 길이는 ", .apaRange(cd$len, 1), "문항, RMSE는 ", .apaRange(cd$rmse, 3), "였다(", .apaTabNo(cn),
            "). 문제은행의 정보가 적은 극단 능력 구간에서 검사가 길어지고 오차가 커지는지 확인한다."))
    }
    st <- .apaImgState(r$condPlot); if (!is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plotCond", st, cn$fig(), "능력 구간별 측정 정확도와 검사 길이")
    st <- .apaImgState(r$expoPlot); if (!is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plotExpo", st, cn$fig(), "문항 노출률")
    .apaOut(tabs, figs, paras, refs)
}

# ================================================================ MST 시뮬레이션
.apaBuild_irtmst <- function(cn, r, o) {
    tabs <- list(); paras <- character(); refs <- c("mirt", "yanMst"); figs <- list()
    sm <- .apaDF(r$summ); md <- .apaDF(r$modules)
    if (is.null(sm) || is.null(md)) return(.apaOut())
    bank <- .apaDF(r$bank); ds <- gsub("(.)(?=.)", "\\1-", o$design, perl = TRUE)
    tabs[[length(tabs) + 1]] <- .apaTab(cn, r$modules, "단계적 적응형 검사의 모듈 구성", drop = "items",
        header = list(stage = "단계", module = "모듈", n = "문항 수", target = "목표 θ", a = "<i>a</i> 평균", b = "<i>b</i> 평균", expo = "노출률"),
        note = "노출률은 그 모듈을 받은 가상 피험자의 비율이다.")
    paras <- c(paras, paste0("문제은행(", if (!is.null(bank)) paste0(.apaEsc(bank$value[1]), "문항, ", .apaEsc(bank$value[2]), " 자료로 보정") else "",
        ")에서 ", ds, " 설계의 단계적 적응형 검사(MST; Yan et al., 2014)를 조립하여 가상 피험자 ", .apaI(o$nsim), "명에게 모의 실시하였다. 모듈은 단계별 목표 능력에서 정보가 가장 큰 문항을 차례로 배정하여 구성하였고(",
        .apaTabNo(cn), "), 한 피험자가 푸는 문항은 ", sm$len[1], "문항이었다. 라우팅은 ", if (o$routing == "nc") "앞 단계까지의 정답 수를" else paste0("앞 단계까지의 ", o$estimator, " 능력 추정값을"),
        " 기준으로 하였으며, 최종 능력은 ", o$estimator, "로 추정하였다."))
    tabs[[length(tabs) + 1]] <- .apaTab(cn, r$summ, "MST, CAT, 고정형 검사의 측정 정밀도",
        header = list(name = "검사", len = "문항 수", bank = "쓰인 은행 문항", r = "<i>r</i>(θ, θ̂)", bias = "편향", rmse = "RMSE", se = "평균 <i>SE</i>"),
        fmt = list(r = function(x) .apaN(x, 3, FALSE), rmse = function(x) .apaN(x, 3), se = function(x) .apaN(x, 3), bias = function(x) .apaN(x, 3)),
        note = "네 검사는 같은 가상 피험자의 같은 응답 자료를 썼다.")
    paras <- c(paras, paste0("참 능력과 추정 능력의 RMSE는 MST ", .apaN(sm$rmse[1], 3), ", 같은 길이의 CAT ", .apaN(sm$rmse[2], 3), ", 고정형 검사 ", .apaN(sm$rmse[3], 3),
        ", 전체 문항 ", .apaN(sm$rmse[4], 3), "이었다(", .apaTabNo(cn), "). 참 능력과의 상관은 MST ", .apaN(sm$r[1], 3, FALSE), ", CAT ", .apaN(sm$r[2], 3, FALSE), ", 고정형 ", .apaN(sm$r[3], 3, FALSE), "이었다."))
    rt <- .apaDF(r$route)
    if (!is.null(rt)) {
        ac <- vapply(split(rt, rt$stage), function(d) sum(d$n * d$hit, na.rm = TRUE) / sum(d$n), 1)
        paras <- c(paras, paste0("참 능력으로 보아 가야 할 모듈로 보내진 비율은 ", paste0(names(ac), "단계 ", .apaN(100 * ac, 1), "%", collapse = ", "),
            "였다. 라우팅 모듈은 모든 피험자에게 나오므로, 실제 운영에서는 여러 벌의 패널을 만들어 노출을 나눌 필요가 있다."))
    }
    st <- .apaImgState(r$infoPlot); if (!is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plotInfo", st, cn$fig(), "단계별 모듈 정보함수")
    st <- .apaImgState(r$condPlot); if (!is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plotCond", st, cn$fig(), "능력 구간별 RMSE")
    .apaOut(tabs, figs, paras, refs)
}

# ================================================================ 모형 비교
.apaBuild_irtcompare <- function(cn, r, o) {
    tabs <- list(); paras <- character(); refs <- c("mirt", "burnham"); figs <- list()
    cp <- .apaDF(r$comp)
    if (is.null(cp)) return(.apaOut())
    tabs[[length(tabs) + 1]] <- .apaTab(cn, r$comp, "IRT 모형 비교", header = list(model = "모형", chisq = "Δχ²", df = "Δ<i>df</i>"),
        note = "Δχ²는 바로 위의 더 간단한 모형과 비교한 우도비 검정이다.")
    ba <- cp$model[which.min(cp$aic)]; bb <- cp$model[which.min(cp$bic)]
    polyM <- any(as.character(cp$model) %in% c("PCM", "GPCM", "GRM"))
    s <- character()
    for (i in seq_len(nrow(cp))) if (!is.na(cp$chisq[i]))
        s <- c(s, paste0(.apaEsc(cp$model[i]), "은 ", .apaEsc(cp$model[i - 1]), "보다 Δχ²(", .apaI(cp$df[i]), ") = ", .apaN(cp$chisq[i]), ", ", .apaPtxt(cp$p[i]),
            "로 ", if (!is.na(cp$p[i]) && cp$p[i] < .05) "유의하게 더 잘 맞았다" else "유의하게 낫지 않았다"))
    paras <- c(paras, paste0(nrow(cp), "개 IRT 모형을 같은 자료에 적합하여 비교하였다(", .apaTabNo(cn), "). ", if (length(s) > 0) paste0(paste(s, collapse = "; "), ". ") else "",
        "AIC는 ", .apaEsc(ba), ", BIC는 ", .apaEsc(bb), "에서 가장 작았다", if (ba != bb) ". 두 기준이 다른 모형을 고를 때는 BIC가 모수가 적은 모형을 선호한다는 점(Burnham &amp; Anderson, 2004)과 표본 크기, 문항 모수의 해석 가능성을 함께 고려한다" else "", ". ",
        if (polyM) "다분 문항의 IRT 모형 선택 지수를 비교한 모의실험(Kang, Cohen, &amp; Sung, 2009)" else "이분 IRT 모형 선택 방법을 비교한 모의실험(Kang &amp; Cohen, 2007)",
        "에서 정보 기준과 우도비 검정의 정확도는 표본 크기와 참 모형에 따라 달랐으므로, 한 지표만으로 모형을 고르지 않고 여러 지표가 같은 모형을 가리키는지 확인하였다."))
    refs <- c(refs, if (polyM) "kangCohenSung" else "kangCohen")
    m2 <- .apaDF(r$m2tab)
    if (!is.null(m2)) {
        refs <- c(refs, "maydeu")
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$m2tab, "모형별 제한정보 적합도", header = list(model = "모형", stat = "<i>M</i><sub>2</sub>"),
            fmt = list(rmsea = .apaF3, srmsr = .apaF3, cfi = .apaF3, tli = .apaF3))
        paras <- c(paras, paste0("제한정보 적합도(", .apaTabNo(cn), ")에서 RMSEA는 ", paste0(.apaEsc(m2$model), " ", .apaF3(m2$rmsea), collapse = ", "),
            "였다. RMSEA와 SRMSR이 .05 이하이면 근사 적합이 좋은 것으로 본다(Maydeu-Olivares &amp; Joe, 2014)."))
    }
    if (!is.null(.apaDF(r$theta)))
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$theta, "선택한 모형의 능력 추정값(EAP) 요약", header = list(mse = "평균 <i>SE</i>", rsum = "합산점수와 상관", rel = "경험적 신뢰도"),
            fmt = list(rsum = .apaF2z, rel = .apaF2z))
    st <- .apaImgState(r$tif); if (!is.null(st)) figs[[1]] <- .apaFigState(".plotTif", st, cn$fig(), "모형별 검사정보함수")
    .apaOut(tabs, figs, paras, refs)
}

# ================================================================ Rasch 분석
.apaBuild_irtrasch <- function(cn, r, o) {
    tabs <- list(); paras <- character(); refs <- c("eRm", "TAM", "wrightMasters", "boone"); figs <- list()
    est <- .apaDF(r$est)
    if (is.null(est)) return(.apaOut())
    mdl <- .apaInfo(r$info, "모형"); dat <- .apaInfo(r$info, "자료")
    tabs[[length(tabs) + 1]] <- .apaTab(cn, r$est, "추정 방식별 문항 난이도", note = "문항 난이도 평균을 0으로 맞추었다. CMLE = 조건부 최대우도, MMLE = 주변 최대우도, JMLE = 결합 최대우도.")
    paras <- c(paras, paste0(if (!is.na(dat)) paste0(.apaEsc(dat), " 자료에 ") else "", if (!is.na(mdl)) .apaEsc(mdl) else "Rasch 모형", "을 적용하였다(eRm: Mair &amp; Hatzinger, 2007; TAM: Robitzsch 외, 2024). 보고는 Rasch 분석 적용 지침(Boone, 2016)에 따라 ",
        .apaSeq(c("문항 난이도", if (!is.null(.apaDF(r$ifit))) "문항 적합도", if (!is.null(.apaDF(r$sep))) "분리 지수와 신뢰도", if (!is.null(.apaDF(r$lr))) "모형 가정(문항 모수 불변성)")), " ",
        "문항 난이도는 ", .apaRange(unlist(est[vapply(est, is.numeric, TRUE) & !grepl("_se$", names(est))][1])), " 로짓에 분포하였다(", .apaTabNo(cn), ")."))
    ft <- .apaDF(r$ifit)
    if (!is.null(ft)) {
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$ifit, "문항 적합도", header = list(outfit = "outfit MNSQ", outz = "outfit <i>t</i>", infit = "infit MNSQ", inz = "infit <i>t</i>"),
            note = "MNSQ = 평균제곱 적합도 통계량. 0.5~1.5를 흔히 생산적 측정의 허용 범위로 본다.")
        bad <- as.character(ft$item[(!is.na(ft$infit) & (ft$infit < .5 | ft$infit > 1.5)) | (!is.na(ft$outfit) & (ft$outfit < .5 | ft$outfit > 1.5))])
        paras <- c(paras, paste0("문항 적합도(", .apaTabNo(cn), ")에서 infit MNSQ는 ", .apaRange(ft$infit), ", outfit MNSQ는 ", .apaRange(ft$outfit), "였다. ",
            "평균제곱 적합도 0.5~1.5를 측정에 생산적인 범위로 보는 기준(Linacre, 2002)으로 ",
            if (length(bad) == 0) "모든 문항이 이 범위 안에 있었다." else paste0(.apaList(bad), "이 이 범위를 벗어나 검토가 필요하다. 1.5보다 크면 예상 밖의 응답(무작위 응답, 문항 결함)이, 0.5보다 작으면 지나치게 예측 가능한 응답(중복 문항)이 의심된다.")))
        refs <- c(refs, "linacre2002")
    }
    sp <- .apaDF(r$sep)
    if (!is.null(sp)) {
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$sep, "분리 지수와 신뢰도", header = list(facet = "대상", sd = "<i>SD</i>", rmse = "RMSE", g = "분리 지수 <i>G</i>", strata = "층 수", rel = "분리 신뢰도"),
            fmt = list(rel = .apaF2z), note = "층 수 = (4<i>G</i> + 1)/3 (Wright &amp; Masters, 1982).")
        paras <- c(paras, paste0("분리 지수(", .apaTabNo(cn), ")는 ", paste0(.apaEsc(sp$facet), " <i>G</i> = ", .apaN(sp$g), "(신뢰도 ", .apaF2z(sp$rel), ")", collapse = ", "),
            "였다. 피험자 분리 신뢰도는 고전검사이론의 신뢰도와 비슷하게 해석하며, 분리 지수 <i>G</i>로 구별되는 능력 층의 수는 (4<i>G</i> + 1)/3이다(Wright &amp; Masters, 1982).",
            { k <- grep("피험자|person|학생", sp$facet)[1]; if (!is.na(k) && is.finite(sp$g[k])) paste0(" 이 검사는 학생을 약 ", .apaN((4 * sp$g[k] + 1) / 3, 1), "개 능력 층으로 구별할 수 있다.") else "" }))
    }
    lr <- .apaDF(r$lr)
    if (!is.null(lr)) {
        refs <- c(refs, "andersen")
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$lr, "Andersen 우도비 검정", header = list(test = "분할 기준", lr = "LR"))
        paras <- c(paras, paste0("집단을 나누어 문항 모수의 불변성을 검정한 Andersen(1973)의 우도비 검정은 ",
            paste0(.apaEsc(lr$test), " χ²(", .apaI(lr$df), ") = ", .apaN(lr$lr), ", ", vapply(lr$p, .apaPtxt, ""), collapse = "; "), "였다(", .apaTabNo(cn), ")."))
    }
    if (!is.null(.apaDF(r$thr)))
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$thr, "범주 문턱(Andrich 문턱)", header = list(dis = "순서"), note = "문턱이 커지는 순서가 아니면 '무질서'로 표시하였다.")
    st <- .apaImgState(r$wright); if (!is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plotWright", st, cn$fig(), "문항-피험자 지도(Wright map)")
    st <- .apaImgState(r$lrPlot); if (!is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plotLR", st, cn$fig(), "두 집단의 문항 난이도 비교")
    .apaOut(tabs, figs, paras, refs)
}

# ================================================================ 다국면 Rasch
.apaBuild_irtmfrm <- function(cn, r, o) {
    tabs <- list(); paras <- character(); refs <- c("TAM", "linacre", "eckes", "myford", "linacre2002"); figs <- list()
    dat <- .apaInfo(r$info, "자료")
    keys <- try(r$facetTabs$itemKeys, silent = TRUE)
    if (inherits(keys, "try-error")) keys <- list()
    paras <- c(paras, paste0("채점 결과에 다국면 Rasch 모형(Linacre, 1989)을 적용하여 피험자 능력, 채점자 엄격성, 채점 기준 난이도를 같은 로짓 척도에 놓았다. ",
        if (!is.na(dat)) paste0("자료는 ", .apaEsc(dat), "이다. ") else "", "모형은 TAM 패키지(Robitzsch 외, 2024)로 추정하였다. ",
        "보고는 채점자 매개 평가의 다국면 Rasch 분석 절차(Eckes, 2011)와 채점자 효과 탐지 방법(Myford &amp; Wolfe, 2003)에 따라 ",
        .apaSeq(c("국면별 측정값과 적합도", if (!is.null(.apaDF(r$sep))) "분리 지수", if (!is.null(.apaDF(r$bias))) "국면 간 상호작용(편향)")), " 요소의 적합도는 infit 평균제곱 0.5~1.5(Linacre, 2002)를 기준으로 판단하였다."))
    for (k in keys) {
        tb <- r$facetTabs$get(key = k)
        d <- .apaDF(tb)
        if (is.null(d)) next
        tabs[[length(tabs) + 1]] <- .apaTab(cn, tb, paste0("국면별 측정값: ", .apaEsc(k)),
            header = list(el = "요소", m = "측정값(로짓)", infit = "infit MNSQ", inz = "infit <i>t</i>", outfit = "outfit MNSQ", outz = "outfit <i>t</i>"),
            note = "공정 평균은 다른 국면을 평균 수준으로 맞추었을 때의 기대 점수이다.")
        bad <- as.character(d$el[!is.na(d$infit) & (d$infit < .5 | d$infit > 1.5)])
        paras <- c(paras, paste0(.apaEsc(k), " 국면의 측정값은 ", .apaRange(d$m), " 로짓(", .apaTabNo(cn), ")",
            if ("fair" %in% names(d) && any(!is.na(d$fair))) paste0(", 공정 평균은 ", .apaRange(d$fair)) else "",
            "였고, infit MNSQ가 0.5~1.5를 벗어난 요소는 ", if (length(bad) == 0) "없었다." else paste0(.apaList(bad), "였다.")))
    }
    sp <- .apaDF(r$sep)
    if (!is.null(sp)) {
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$sep, "국면별 분리 지수·신뢰도와 동질성 검정", header = list(facet = "국면", g = "분리 지수", strata = "층 수", rel = "신뢰도", x2 = "χ²"),
            fmt = list(rel = .apaF2z), note = "χ²는 국면 안의 모든 요소가 같다는 고정 효과 동질성 검정이다.")
        paras <- c(paras, paste0("분리 신뢰도(", .apaTabNo(cn), ")는 ", paste0(.apaEsc(sp$facet), " ", .apaF2z(sp$rel), collapse = ", "),
            "였다. 채점자 국면의 분리 신뢰도가 높다는 것은 채점자 간 엄격성 차이가 뚜렷하다는 뜻으로, 피험자 국면과 반대로 해석한다(Myford &amp; Wolfe, 2003). 채점자 간 엄격성 차이가 크면 학생 점수는 원점수 대신 엄격성을 보정한 공정 평균이나 측정값으로 보고하는 것이 바람직하다(Eckes, 2011)."))
    }
    if (!is.null(.apaDF(r$steps))) tabs[[length(tabs) + 1]] <- .apaTab(cn, r$steps, "평정 척도 문턱", header = list(scale = "척도", step = "단계", est = "추정값"))
    bs <- .apaDF(r$bias)
    if (!is.null(bs)) {
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$bias, "상호작용(편향) 분석", header = list(a = "요소 1", b = "요소 2", est = "편향(로짓)", t = "<i>t</i>", flag = "표시"),
            note = "|<i>t</i>| ≥ 2인 조합을 표시하였다.")
        fl <- bs[!is.na(bs$flag) & nzchar(as.character(bs$flag)), , drop = FALSE]
        fl <- fl[order(-abs(fl$t)), , drop = FALSE]
        paras <- c(paras, paste0("국면 간 상호작용(편향) 분석 결과(", .apaTabNo(cn), "), ",
            if (nrow(fl) == 0) "|<i>t</i>| ≥ 2인 조합은 없었다." else paste0(nrow(fl), "개 조합이 |<i>t</i>| ≥ 2였다(가장 큰 조합: ", .apaEsc(fl$a[1]), " × ", .apaEsc(fl$b[1]), ", 편향 = ", .apaN(fl$est[1]), ", <i>t</i> = ", .apaN(fl$t[1]), ").")))
    }
    st <- .apaImgState(r$wright); if (!is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plotWright", st, cn$fig(), "국면 지도")
    st <- .apaImgState(r$biasPlot); if (!is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plotBias", st, cn$fig(), "국면 간 상호작용(편향)")
    .apaOut(tabs, figs, paras, refs)
}

# ================================================================ 인지진단
.apaBuild_cdm <- function(cn, r, o) {
    tabs <- list(); paras <- character(); refs <- c("GDINA", "gdina", "sessoms"); figs <- list()
    ft <- .apaDF(r$fit)
    if (is.null(ft)) return(.apaOut())
    dat <- .apaInfo(r$info, "자료"); mdl <- .apaInfo(r$info, "모형")
    mlab <- c(GDINA = "G-DINA", DINA = "DINA", DINO = "DINO", ACDM = "A-CDM", LLM = "LLM", RRUM = "R-RUM")
    im <- .apaInfo(r$info, "문항 모형")
    isSeq <- !is.na(im) && grepl("^순차", im)
    if (is.na(mdl)) mdl <- paste0(if (isSeq) "순차 " else "", if (o$model %in% names(mlab)) mlab[[o$model]] else o$model, " 모형")
    if (isSeq) refs <- c(refs, "seqgdina")
    paras <- c(paras, paste0(if (!is.na(dat)) paste0(.apaEsc(dat), " 자료에 ") else "", .apaEsc(mdl),
        if (isSeq) "(Ma &amp; de la Torre, 2016)" else "", "을 적용하였다.",
        if (isSeq) " 부분 점수 문항은 한 점수 단계에서 다음 단계로 넘어갈 확률을 단계마다 인지진단 모형으로 나타냈다." else "",
        " 모수는 GDINA 패키지(Ma &amp; de la Torre, 2020)로 추정하였다. 인지진단 모형 적용 연구를 검토한 Sessoms와 Henson(2018)의 권고에 따라 ",
        .apaJ(.apaSeq(c(if (!is.null(.apaDF(r$qv))) "Q행렬의 근거와 타당화" else "Q행렬의 근거",
            if (!is.null(.apaDF(r$abs))) "모형 적합도(상대·절대)" else "모형 상대 적합도", if (!is.null(.apaDF(r$pars))) "문항 모수",
            if (!is.null(.apaDF(r$acc)) || !is.null(.apaDF(r$prev))) "분류의 정확도와 일관성"), seq = FALSE), "을", "를"), " 함께 보고하였다."))
    tabs[[length(tabs) + 1]] <- .apaTab(cn, r$fit, "인지진단 모형의 상대 적합도", header = list(model = "모형", dev = "편차(−2LL)"))
    ab <- .apaDF(r$abs)
    if (!is.null(ab) && any(!is.na(ab$m2))) {
        refs <- c(refs, "maydeu")
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$abs, "인지진단 모형의 절대 적합도", header = list(m2 = "<i>M</i><sub>2</sub>", lo = "RMSEA 90% 하한", hi = "RMSEA 90% 상한"),
            fmt = list(rmsea = .apaF3, lo = .apaF3, hi = .apaF3, srmsr = .apaF3))
        paras <- c(paras, paste0("절대 적합도는 <i>M</i><sub>2</sub>(", .apaI(ab$df[1]), ") = ", .apaN(ab$m2[1]), ", ", .apaPtxt(ab$p[1]), ", RMSEA<sub>2</sub> = ", .apaF3(ab$rmsea[1]),
            ", SRMSR = ", .apaF3(ab$srmsr[1]), "였다(", .apaTabNo(cn), "). RMSEA<sub>2</sub>와 SRMSR이 .05 이하이면 근사 적합이 좋다고 보는 기준(Maydeu-Olivares &amp; Joe, 2014)에 비추어 모형 적합도는 ",
            .apaFitWord(ab$rmsea[1], ab$srmsr[1]), "."))
    }
    pr <- .apaDF(r$prev)
    if (!is.null(pr)) {
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$prev, "인지요소별 숙달률과 분류 정확도", header = list(att = "인지요소", label = "이름", p = "숙달률", acc = "분류 정확도", cons = "분류 일관성"),
            fmt = list(p = .apaF2z, acc = .apaF2z, cons = .apaF2z))
        paras <- c(paras, paste0("인지요소 숙달률은 ", paste0(.apaEsc(pr$att), " ", .apaF2z(pr$p), collapse = ", "), "였다(", .apaTabNo(cn), ").",
            if (any(!is.na(pr$acc))) paste0(" 인지요소별 분류 정확도는 ", .apaRange(pr$acc, 2, FALSE), "였다.") else ""))
    }
    ac <- .apaDF(r$acc)
    if (!is.null(ac)) {
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$acc, "분류 정확도와 일관성", header = list(level = "수준", acc = "정확도", cons = "일관성"), fmt = list(acc = .apaF2z, cons = .apaF2z))
        refs <- c(refs, "wangCA")
        paras <- c(paras, paste0("분류의 정확도와 일관성은 Wang 외(2015)의 방법으로 추정하였다. 프로파일 수준의 분류 정확도는 ", .apaF2z(ac$acc[1]), ", 일관성은 ", .apaF2z(ac$cons[1]), "였다(", .apaTabNo(cn), "). ",
            "프로파일 수준의 값은 인지요소가 많을수록 낮아지므로, 개별 학생 보고에는 인지요소 수준의 정확도를 함께 제시한다."))
    }
    if (!is.null(.apaDF(r$pars)))
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$pars, "문항 모수 추정값", drop = "detail", header = list(model = "모형"),
            note = "<i>g</i> = 추측, <i>s</i> = 실수. 1 − <i>s</i> − <i>g</i>(또는 P(1) − P(0))가 클수록 숙달자와 미숙달자를 잘 구별한다.")
    qv <- .apaDF(r$qv)
    if (!is.null(qv)) {
        refs <- c(refs, "pvaf")
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$qv, "Q행렬 타당화 결과", header = list(orig = "지정 q벡터", pvafo = "PVAF(지정)", sug = "제안 q벡터", pvafs = "PVAF(제안)"),
            fmt = list(pvafo = .apaF2z, pvafs = .apaF2z))
        ch <- as.character(qv$item[as.character(qv$orig) != as.character(qv$sug)])
        paras <- c(paras, paste0("PVAF 방법(de la Torre &amp; Chiu, 2016)으로 Q행렬을 타당화한 결과(", .apaTabNo(cn), "), ",
            if (length(ch) == 0) "수정이 제안된 문항은 없었다." else paste0(.apaList(ch), "의 q벡터 수정이 제안되었다. 제안은 내용 전문가 검토를 거쳐 받아들인다.")))
    }
    df <- .apaDF(r$difTab)
    if (!is.null(df)) {
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$difTab, "인지진단 DIF 검정", header = list(x2 = "χ²", ph = "Holm <i>p</i>", ua = "UA"))
        fl <- as.character(df$item[!is.na(df$ph) & df$ph < .05])
        paras <- c(paras, paste0("집단 간 문항 모수 차이를 Wald 검정한 결과, Holm 보정 후 ", if (length(fl) == 0) "DIF 문항은 없었다." else paste0(.apaList(fl), "에서 DIF가 나타났다."), "(", .apaTabNo(cn), ")."))
    }
    st <- .apaImgState(r$prevPlot); if (!is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plotPrev", st, cn$fig(), "인지요소별 숙달률")
    st <- .apaImgState(r$clusterPlot); if (!is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plotCluster", st, cn$fig(), "학급별 인지요소 숙달 확률")
    .apaOut(tabs, figs, paras, refs)
}

.apaBuild_npcd <- function(cn, r, o) {
    tabs <- list(); paras <- character(); refs <- c("npc", "kwak2017"); figs <- list()
    pr <- .apaDF(r$prev)
    if (is.null(pr)) return(.apaOut())
    dat <- .apaInfo(r$info, "자료"); mth <- .apaInfo(r$info, "방법"); und <- .apaInfo(r$info, "판정 보류")
    nS <- suppressWarnings(as.numeric(sub("^N = ([0-9]+),.*$", "\\1", dat)))
    if (o$method == "gnpc") refs <- c(refs, "gnpc")
    paras <- c(paras, paste0(if (!is.na(dat)) paste0(.apaEsc(dat), " 자료를 ") else "", "비모수 인지진단 방법인 ", .apaEsc(strsplit(mth, "(", fixed = TRUE)[[1]][1]),
        "으로 분류하였다(", if (o$method == "gnpc") "Chiu, Sun, &amp; Bian, 2018" else "Chiu &amp; Douglas, 2013",
        "). 이 방법은 모형 모수를 추정하지 않고, Q행렬로 정해지는 숙달 프로파일별 이상 응답과 학생 응답의 거리가 가장 작은 프로파일로 학생을 분류한다. ",
        if (is.na(nS) || nS < 100) "따라서 표본이 작은 학급 단위 진단에 알맞으며, 모의 실험에서도 표본이 100명 미만이면 비모수 방법이 DINA 모형보다 인지요소 프로파일을 더 정확하게 추정하였다(곽현석, 2017). "
        else paste0("비모수 방법이 DINA 모형보다 정확하였던 것은 표본이 100명 미만일 때였으므로(곽현석, 2017), 이 자료처럼 표본이 ", nS, "명이면 모수적 인지진단 모형의 결과와 함께 비교하는 것이 좋다. "),
        "가장 가까운 프로파일이 둘 이상인 경우 그 프로파일들이 엇갈리는 인지요소는 판정을 보류하였다", if (!is.na(und)) paste0("(학생 × 인지요소 ", .apaEsc(strsplit(und, " (", fixed = TRUE)[[1]][1]), ")") else "", "."))
    tabs[[length(tabs) + 1]] <- .apaTab(cn, r$prev, "인지요소별 숙달 판정 인원", header = list(att = "인지요소", label = "이름", nm = "숙달", nn = "미숙달", nu = "판정 보류",
        p = "숙달 비율", mar = "판정 여유(중앙값)"), fmt = list(p = .apaF2z),
        note = "숙달 비율은 판정된 학생 기준이다. 판정 여유는 판정을 뒤집는 가장 가까운 프로파일까지의 거리 차이다.")
    paras <- c(paras, paste0("인지요소별 숙달 비율은 ", paste0(.apaEsc(pr$label), " ", .apaF2z(pr$p), collapse = ", "), "였다(", .apaTabNo(cn), ")."))
    it <- .apaDF(r$itemTab)
    if (!is.null(it)) {
        tabs[[length(tabs) + 1]] <- .apaTab(cn, r$itemTab, "분류 결과로 본 문항 점검", header = list(req = "필요한 인지요소", p = "정답률", n1 = "숙달 <i>n</i>",
            slip = "숙달 학생 오답률", n0 = "미숙달 <i>n</i>", guess = "미숙달 학생 정답률", agree = "일치율", flag = "점검"),
            fmt = list(p = .apaF2z, slip = .apaF2z, guess = .apaF2z, agree = .apaF2z))
        fg <- as.character(it$flag); fg[is.na(fg) | fg == "NA"] <- ""
        fl <- as.character(it$item[nzchar(fg) & !grepl("^한쪽", fg)])
        paras <- c(paras, paste0("분류 결과로 문항을 점검한 결과(", .apaTabNo(cn), "), ", if (length(fl) == 0) "숙달 학생의 오답률이나 미숙달 학생의 정답률이 .40을 넘는 문항은 없었다."
            else paste0(.apaList(fl), "에서 숙달 학생의 오답률 또는 미숙달 학생의 정답률이 .40을 넘어 Q행렬 지정과 문항 내용을 검토할 필요가 있었다.")))
    }
    st <- .apaImgState(r$prevPlot); if (!is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plotPrev", st, cn$fig(), "인지요소별 숙달·미숙달·판정 보류 인원")
    st <- .apaImgState(r$clusterPlot); if (!is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plotCluster", st, cn$fig(), "학급별 인지요소 숙달 비율")
    .apaOut(tabs, figs, paras, refs)
}

# 클래스 공통: .run 뒤에 붙는 단계
.apaRunPrivate <- function(fun) list(
    .apaAfter = function() {
        private$.apaRun(function(cn) {
            res <- fun(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        })
    }
)
