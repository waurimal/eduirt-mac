# 논문용 결과 (APA 7판) — 모든 분석 공통 도우미 (1.5.0, 2026-12-06)
# 표: HTML(가로선만, 표 번호 굵게·제목 기울임, 주석), 그림: ggplot에 APA 테마와 '그림 N' 캡션,
# 결과 설명: 분석마다 자동 문단(초안). 결과 항목은 r$apa$tabs(Html), r$apa$fig1·fig2(Image), r$apa$text(Html).

# ---------------------------------------------------------------- 숫자 서식
# d자리 소수, 앞자리 0 생략(lead = FALSE: 상관·신뢰도·p처럼 1을 넘지 않는 값)
.apaN <- function(x, d = 2, lead = TRUE) {
    if (length(x) == 0) return(character(0))
    # 반올림은 jamovi 결과표와 같게 5에서 올림(R round()는 1.625 → 1.62), 0으로 반올림된 음수는 부호를 뗌
    rx <- sign(x) * floor(abs(x) * 10^d + 0.5 + 1e-9) / 10^d
    rx[!is.na(rx) & rx == 0] <- 0
    out <- ifelse(is.na(x) | !is.finite(x), "—", formatC(rx, format = "f", digits = d))
    if (!lead) out <- sub("^(-?)0\\.", "\\1.", out)
    out <- sub("^-", "−", out)
    out
}
.apaI <- function(x) ifelse(is.na(x), "—", formatC(round(x), format = "d", big.mark = ","))
.apaP <- function(p) {
    if (length(p) == 0) return(character(0))
    ifelse(is.na(p), "—", ifelse(p < .001, "&lt; .001", sub("^0\\.", ".", formatC(p, format = "f", digits = 3))))
}
# 문장 안의 p: "p < .001" 또는 "p = .034"
.apaPtxt <- function(p) if (is.na(p)) "p = —" else if (p < .001) "<i>p</i> &lt; .001" else paste0("<i>p</i> = ", .apaP(p))
.apaEsc <- function(x) { x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); gsub(">", "&gt;", x, fixed = TRUE) }
.apaList <- function(x, max = 8) {
    x <- as.character(x)
    if (length(x) == 0) return("")
    if (length(x) > max) return(paste0(paste(x[seq_len(max)], collapse = ", "), " 등 ", length(x), "개"))
    paste(x, collapse = ", ")
}
.apaRange <- function(x, d = 2, lead = TRUE) {
    x <- x[is.finite(x)]
    if (length(x) == 0) return("—")
    lo <- .apaN(min(x), d, lead); hi <- .apaN(max(x), d, lead)
    if (lo == hi) lo else paste0(lo, "~", hi)
}

# 한국어 조사: 앞말(태그 제거)의 끝소리로 고른다. a = 받침 있을 때, b = 없을 때, rieul = ㄹ 받침일 때(으로/로)
.apaJ <- function(x, a, b, rieul = a) {
    t <- gsub("<[^>]+>", "", x)
    for (k in 1:3) t <- sub("[[:space:]]*(\\([^()]*\\)|\\[[^]]*\\])[[:space:]]*$", "", t)   # 괄호 앞 낱말 기준
    t <- sub("[[:space:]]+$", "", t)
    ch <- substr(t, nchar(t), nchar(t))
    if (!nzchar(ch)) return(paste0(x, b))
    cp <- utf8ToInt(ch)
    fin <- if (cp >= 0xAC00 && cp <= 0xD7A3) (cp - 0xAC00) %% 28 else NA
    jong <- if (!is.na(fin)) fin > 0 else if (grepl("[013678]", ch)) TRUE else if (grepl("[LMNRlmnr]", ch)) TRUE else FALSE
    isR <- if (!is.na(fin)) fin == 8 else grepl("[178LRlr]", ch)
    paste0(x, if (!jong) b else if (isR) rieul else a)
}
.apaIda <- function(x) .apaJ(x, "이었다", "였다")   # 이었다/였다
.apaRo <- function(x) .apaJ(x, "으로", "로", "로")      # 으로/로
.apaEun <- function(x) .apaJ(x, "은", "는")                        # 은/는
.apaI2 <- function(x) .apaJ(x, "이", "가")                         # 이/가
.apaGwa <- function(x) .apaJ(x, "과", "와")                        # 과/와

# 문단 전체의 조사 고치기: 숫자·영문 뒤의 이었다/였다, 으로/로, 은/는을 끝소리에 맞춘다(한글 뒤는 그대로)
.apaFixJosa <- function(x) {
    pat <- "(이었다|였다|이었고|였고|이었으며|였으며|으로|로|은|는)(?=[[:space:].,;:()<—]|$)"
    vapply(x, function(t) {
        m <- gregexpr(pat, t, perl = TRUE)[[1]]
        if (m[1] < 0) return(t)
        for (i in rev(seq_along(m))) {
            st <- m[i]; len <- attr(m, "match.length")[i]
            pre <- substr(t, 1, st - 1)
            p2 <- gsub("<[^>]+>", "", pre)
            for (k in 1:3) p2 <- sub("[[:space:]]*(\\([^()]*\\)|\\[[^]]*\\])[[:space:]]*$", "", p2)
            ch <- substr(p2, nchar(p2), nchar(p2))
            if (!grepl("[0-9A-Za-z]", ch) || grepl("[[:space:]]$", pre)) next
            w <- substr(t, st, st + len - 1)
            rep <- if (w %in% c("이었다", "였다")) .apaIda(ch) else if (w %in% c("이었고", "였고")) .apaJ(ch, "이었고", "였고")
                else if (w %in% c("이었으며", "였으며")) .apaJ(ch, "이었으며", "였으며") else if (w %in% c("으로", "로")) .apaRo(ch) else .apaEun(ch)
            t <- paste0(pre, substring(rep, 2), substr(t, st + len, nchar(t)))
        }
        t
    }, "", USE.NAMES = FALSE)
}

# ---------------------------------------------------------------- 표
.APA_FONT <- "font-family:'Times New Roman','바탕',Batang,serif; color:#000;"

# 열 너비 어림(px): 태그를 뺀 글자 수 기준, 한글은 두 배
.apaColPx <- function(x) {
    t <- gsub("&[a-z]+;", "x", gsub("<[^>]+>", "", as.character(x)))
    n <- nchar(t) * 6.3 + nchar(gsub("[ -~]", "", t)) * 9   # 12pt Times 어림, 한글은 거의 두 배
    max(c(n, 6), na.rm = TRUE) + 16
}

# df: 문자 데이터 프레임(첫 열은 왼쪽, 나머지 가운데 정렬). header: 열 제목(HTML 허용), spanner: list(c(제목, 시작열, 끝열), ...)
# 가로로 긴 표(어림 너비 > maxPx): 열을 몇 묶음으로 나눠 한 표 안에 위아래로 쌓는다(왼쪽 열은 묶음마다 되풀이).
# 그래도 넓으면 결과창에서 가로 스크롤.
.apaTable <- function(num, title, df, header = names(df), note = NULL, spanner = NULL, left = 1, maxPx = 680) {
    # word-break:keep-all — 한글 열 제목이 글자 단위로 쪼개지지 않고 띄어쓰기에서만 줄을 바꾼다
    th <- "padding:3px 8px; font-weight:normal; text-align:center; vertical-align:bottom; word-break:keep-all;"
    td <- "padding:2px 8px; text-align:center; white-space:nowrap;"
    nc <- ncol(df); left <- min(left, nc)
    wpx <- vapply(seq_len(nc), function(j) max(.apaColPx(df[[j]]), min(.apaColPx(header[j]), 160)), 0)
    # 열 묶음 나누기
    idL <- seq_len(left); rest <- setdiff(seq_len(nc), idL)
    budget <- max(maxPx - sum(wpx[idL]), 200)
    tot <- sum(wpx[rest])
    # 조금 넘는 표(1.15배 이하)는 나누지 않고 스크롤, 나눌 때는 단 너비를 고르게
    budget <- if (tot <= budget * 1.15) Inf else tot / ceiling(tot / budget) * 1.08
    # 행이 1~3개뿐인 넓은 표(적합도 표 등)는 나누는 대신 행과 열을 바꾼다
    if (is.finite(budget) && nrow(df) <= 3 && left == 1 && is.null(spanner)) {
        tdf <- data.frame(a = header[-1], stringsAsFactors = FALSE)
        for (i in seq_len(nrow(df))) tdf[[paste0("v", i)]] <- as.character(unlist(df[i, -1]))
        nt <- paste0(if (is.null(note) || !nzchar(note)) "" else paste0(note, " "), "열이 많아 행과 열을 바꾸어 실었다.")
        return(.apaTable(num, title, tdf, c("", as.character(df[[1]])), note = nt, left = 1, maxPx = Inf))
    }
    groups <- list(); cur <- integer(); w <- 0
    for (j in rest) {
        # 스패너 시작 열에서 그 스패너가 남은 너비에 다 안 들어가면 미리 나눈다(스패너 중간에서 끊기는 일을 줄임)
        spW <- 0
        for (s in spanner) if (as.integer(s[2]) == j) spW <- sum(wpx[intersect(as.integer(s[2]):as.integer(s[3]), rest)])
        if (length(cur) > 0 && (w + wpx[j] > budget || (spW > 0 && spW <= budget && w + spW > budget))) {
            groups[[length(groups) + 1]] <- cur; cur <- integer(); w <- 0
        }
        cur <- c(cur, j); w <- w + wpx[j]
    }
    if (length(cur) > 0 || length(groups) == 0) groups[[length(groups) + 1]] <- cur
    split <- length(groups) > 1

    h <- paste0('<div style="', .APA_FONT, ' margin:14px 0 18px 0; font-size:12pt;">',
        '<div style="font-weight:bold;">', num, '</div>',
        '<div style="font-style:italic; margin-bottom:6px;">', title, '</div>',
        '<div style="overflow-x:auto; max-width:100%; padding-bottom:2px;">',
        '<table style="border-collapse:collapse; border-top:1.5px solid #000; border-bottom:1.5px solid #000;">')
    ncell <- left + max(vapply(groups, length, 0L))
    for (g in seq_along(groups)) {
        cols <- c(idL, groups[[g]])
        pad <- ncell - length(cols)   # 마지막 묶음이 짧으면 빈 칸으로 채움
        sec <- if (g == 1) '<thead>' else '<tbody>'
        top <- if (g > 1) ' border-top:1.5px solid #000;' else ''
        # 스패너(이 묶음 안으로 잘라서)
        sps <- Filter(function(s) any(cols %in% as.integer(s[2]):as.integer(s[3])), spanner)
        if (length(sps) > 0) {
            sec <- paste0(sec, '<tr>')
            k <- 1
            while (k <= length(cols)) {
                sp <- Filter(function(s) cols[k] %in% as.integer(s[2]):as.integer(s[3]), sps)
                if (length(sp) > 0) {
                    rng <- as.integer(sp[[1]][2]):as.integer(sp[[1]][3])
                    wd <- 1; while (k + wd <= length(cols) && cols[k + wd] %in% rng) wd <- wd + 1
                    sec <- paste0(sec, '<th colspan="', wd, '" style="', th, top, ' border-bottom:1px solid #000;">', sp[[1]][1], '</th>')
                    k <- k + wd
                } else {
                    sec <- paste0(sec, '<th style="', th, top, '"></th>'); k <- k + 1
                }
            }
            if (pad > 0) sec <- paste0(sec, '<th colspan="', pad, '" style="', th, top, '"></th>')
            sec <- paste0(sec, '</tr>')
            top <- ''
        }
        sec <- paste0(sec, '<tr>')
        for (k in seq_along(cols))
            sec <- paste0(sec, '<th style="', th, if (k <= left) ' text-align:left;' else '', top, ' border-bottom:1px solid #000;">', header[cols[k]], '</th>')
        if (pad > 0) sec <- paste0(sec, '<th colspan="', pad, '" style="', th, top, ' border-bottom:1px solid #000;"></th>')
        sec <- paste0(sec, '</tr>', if (g == 1) '</thead><tbody>' else '')
        for (i in seq_len(nrow(df))) {
            sec <- paste0(sec, '<tr>')
            for (k in seq_along(cols))
                sec <- paste0(sec, '<td style="', td, if (k <= left) ' text-align:left;' else '', '">', df[i, cols[k]], '</td>')
            if (pad > 0) sec <- paste0(sec, '<td colspan="', pad, '"></td>')
            sec <- paste0(sec, '</tr>')
        }
        h <- paste0(h, sec, '</tbody>')
    }
    h <- paste0(h, '</table></div>')
    if (split) note <- paste0(if (is.null(note) || !nzchar(note)) "" else paste0(note, " "),
        "열이 많아 표를 ", length(groups), "단으로 나누어 실었다(왼쪽 열은 단마다 되풀이).")
    if (!is.null(note) && nzchar(note))
        h <- paste0(h, '<div style="margin-top:4px; font-size:11pt; max-width:640px;"><i>주.</i> ', note, '</div>')
    paste0(h, '</div>')
}

.apaWrap <- function(parts) paste0('<div style="', .APA_FONT, '">', paste(parts, collapse = ""), '</div>')

# 결과 설명 HTML: 문단 벡터
.apaText <- function(paras, head = "결과 기술 예시", refs = character()) {
    p <- paste0('<p style="text-indent:2em; line-height:1.8; margin:0 0 8px 0; font-size:12pt; max-width:680px;">', .apaFixJosa(paras), '</p>', collapse = "")
    paste0('<div style="', .APA_FONT, '">',
        '<div style="font-weight:bold; margin:6px 0 8px 0;">', head, '</div>', p, .apaRefs(refs),
        '<div style="font-family:sans-serif; font-size:9pt; color:#666; margin-top:10px;">',
        '자동으로 만든 초안입니다. 기준값과 해석은 연구 목적·분야 관례에 맞게 고치고, 인용한 기준의 출처를 확인하세요. ',
        '표는 결과창에서 복사해 워드프로세서에 붙여 넣을 수 있습니다.</div></div>')
}

# 참고문헌 목록(APA) — 키는 아래 .APA_REFS
.APA_REFS <- list(
    toland = "Toland, M. D. (2014). Practical guide to conducting an item response theory analysis. <i>The Journal of Early Adolescence, 34</i>(1), 120–151. https://doi.org/10.1177/0272431613511332",
    maydeu2013 = "Maydeu-Olivares, A. (2013). Goodness-of-fit assessment of item response theory models. <i>Measurement: Interdisciplinary Research and Perspectives, 11</i>(3), 71–101. https://doi.org/10.1080/15366367.2013.831680",
    christensen = "Christensen, K. B., Makransky, G., &amp; Horton, M. (2017). Critical values for Yen’s <i>Q</i><sub>3</sub>: Identification of local dependence in the Rasch model using residual correlations. <i>Applied Psychological Measurement, 41</i>(3), 178–194. https://doi.org/10.1177/0146621616677520",
    meade = "Meade, A. W. (2010). A taxonomy of effect size measures for the differential functioning of items and scales. <i>Journal of Applied Psychology, 95</i>(4), 728–743. https://doi.org/10.1037/a0018966",
    kangCohen = "Kang, T., &amp; Cohen, A. S. (2007). IRT model selection methods for dichotomous items. <i>Applied Psychological Measurement, 31</i>(4), 331–358. https://doi.org/10.1177/0146621606292213",
    kangCohenSung = "Kang, T., Cohen, A. S., &amp; Sung, H.-J. (2009). Model selection indices for polytomous items. <i>Applied Psychological Measurement, 33</i>(7), 499–518. https://doi.org/10.1177/0146621608327800",
    deBoeck = "De Boeck, P., &amp; Wilson, M. (Eds.). (2004). <i>Explanatory item response models: A generalized linear and nonlinear approach</i>. Springer. https://doi.org/10.1007/978-1-4757-3990-9",
    kamata = "Kamata, A. (2001). Item analysis by the hierarchical generalized linear model. <i>Journal of Educational Measurement, 38</i>(1), 79–93. https://doi.org/10.1111/j.1745-3984.2001.tb01117.x",
    senCohen = "Sen, S., &amp; Cohen, A. S. (2019). Applications of mixture IRT models: A literature review. <i>Measurement: Interdisciplinary Research and Perspectives, 17</i>(4), 177–191. https://doi.org/10.1080/15366367.2019.1583506",
    thompsonWeiss = "Thompson, N. A., &amp; Weiss, D. J. (2011). A framework for the development of computerized adaptive tests. <i>Practical Assessment, Research, and Evaluation, 16</i>, Article 1. https://doi.org/10.7275/wqzt-9427",
    boone = "Boone, W. J. (2016). Rasch analysis for instrument development: Why, when, and how? <i>CBE—Life Sciences Education, 15</i>(4), Article rm4. https://doi.org/10.1187/cbe.16-04-0148",
    linacre2002 = "Linacre, J. M. (2002). What do infit and outfit, mean-square and standardized mean? <i>Rasch Measurement Transactions, 16</i>(2), 878. https://www.rasch.org/rmt/rmt162f.htm",
    eckes = "Eckes, T. (2011). <i>Introduction to many-facet Rasch measurement: Analyzing and evaluating rater-mediated assessments</i>. Peter Lang. https://doi.org/10.3726/978-3-653-04844-5",
    myford = "Myford, C. M., &amp; Wolfe, E. W. (2003). Detecting and measuring rater effects using many-facet Rasch measurement: Part I. <i>Journal of Applied Measurement, 4</i>(4), 386–422.",
    sessoms = "Sessoms, J., &amp; Henson, R. A. (2018). Applications of diagnostic classification models: A literature review and critical commentary. <i>Measurement: Interdisciplinary Research and Perspectives, 16</i>(1), 1–17. https://doi.org/10.1080/15366367.2018.1435104",
    wangCA = "Wang, W., Song, L., Chen, P., Meng, Y., &amp; Ding, S. (2015). Attribute-level and pattern-level classification consistency and accuracy indices for cognitive diagnostic assessment. <i>Journal of Educational Measurement, 52</i>(4), 457–476. https://doi.org/10.1111/jedm.12096",
    ravand = "Ravand, H., &amp; Robitzsch, A. (2015). Cognitive diagnostic modeling using R. <i>Practical Assessment, Research, and Evaluation, 20</i>, Article 11. https://doi.org/10.7275/5g6f-ak15",
    mirt = "Chalmers, R. P. (2012). mirt: A multidimensional item response theory package for the R environment. <i>Journal of Statistical Software, 48</i>(6), 1\u201329. https://doi.org/10.18637/jss.v048.i06",
    maydeu = "Maydeu-Olivares, A., & Joe, H. (2014). Assessing approximate fit in categorical data analysis. <i>Multivariate Behavioral Research, 49</i>(4), 305\u2013328. https://doi.org/10.1080/00273171.2014.911075",
    orlando = "Orlando, M., & Thissen, D. (2000). Likelihood-based item-fit indices for dichotomous item response theory models. <i>Applied Psychological Measurement, 24</i>(1), 50\u201364. https://doi.org/10.1177/01466216000241003",
    holm = "Holm, S. (1979). A simple sequentially rejective multiple test procedure. <i>Scandinavian Journal of Statistics, 6</i>(2), 65\u201370.",
    baker = "Baker, F. B. (2001). <i>The basics of item response theory</i> (2nd ed.). ERIC Clearinghouse on Assessment and Evaluation.",
    yen = "Yen, W. M. (1984). Effects of local item dependence on the fit and equating performance of the three-parameter logistic model. <i>Applied Psychological Measurement, 8</i>(2), 125\u2013145. https://doi.org/10.1177/014662168400800201",
    eRm = "Mair, P., & Hatzinger, R. (2007). Extended Rasch modeling: The eRm package for the application of IRT models in R. <i>Journal of Statistical Software, 20</i>(9), 1\u201320. https://doi.org/10.18637/jss.v020.i09",
    TAM = "Robitzsch, A., Kiefer, T., & Wu, M. (2024). <i>TAM: Test analysis modules</i> (R package). https://CRAN.R-project.org/package=TAM",
    wrightMasters = "Wright, B. D., & Masters, G. N. (1982). <i>Rating scale analysis</i>. MESA Press.",
    andersen = "Andersen, E. B. (1973). A goodness of fit test for the Rasch model. <i>Psychometrika, 38</i>(1), 123\u2013140. https://doi.org/10.1007/BF02291180",
    linacre = "Linacre, J. M. (1989). <i>Many-facet Rasch measurement</i>. MESA Press.",
    gdina = "de la Torre, J. (2011). The generalized DINA model framework. <i>Psychometrika, 76</i>(2), 179\u2013199. https://doi.org/10.1007/s11336-011-9207-7",
    GDINA = "Ma, W., & de la Torre, J. (2020). GDINA: An R package for cognitive diagnosis modeling. <i>Journal of Statistical Software, 93</i>(14), 1\u201326. https://doi.org/10.18637/jss.v093.i14",
    seqgdina = "Ma, W., & de la Torre, J. (2016). A sequential cognitive diagnosis model for polytomous responses. <i>British Journal of Mathematical and Statistical Psychology, 69</i>(3), 253\u2013275. https://doi.org/10.1111/bmsp.12070",
    npc = "Chiu, C.-Y., & Douglas, J. (2013). A nonparametric approach to cognitive diagnosis by proximity to ideal response patterns. <i>Journal of Classification, 30</i>(2), 225–250. https://doi.org/10.1007/s00357-013-9132-9",
    kwak2017 = "곽현석 (2017). <i>소규모 표본에서 비모수 인지진단모형을 적용한 인지요소 프로파일 추정의 정확성 연구</i> [박사학위논문, 서울교육대학교 교육전문대학원].",
    gnpc = "Chiu, C.-Y., Sun, Y., & Bian, Y. (2018). Cognitive diagnosis for small educational programs: The general nonparametric classification method. <i>Psychometrika, 83</i>(2), 355–375. https://doi.org/10.1007/s11336-017-9595-4",
    pvaf = "de la Torre, J., & Chiu, C.-Y. (2016). A general method of empirical Q-matrix validation. <i>Psychometrika, 81</i>(2), 253\u2013273. https://doi.org/10.1007/s11336-015-9467-8",
    kolenBrennan = "Kolen, M. J., & Brennan, R. L. (2014). <i>Test equating, scaling, and linking: Methods and practices</i> (3rd ed.). Springer. https://doi.org/10.1007/978-1-4939-0317-7",
    stockingLord = "Stocking, M. L., & Lord, F. M. (1983). Developing a common metric in item response theory. <i>Applied Psychological Measurement, 7</i>(2), 201\u2013210. https://doi.org/10.1177/014662168300700208",
    sibtest = "Shealy, R., & Stout, W. (1993). A model-based standardization approach that separates true bias/DIF from group ability differences and detects test bias/DTF as well as item bias/DIF. <i>Psychometrika, 58</i>(2), 159\u2013194. https://doi.org/10.1007/BF02294572",
    lltm = "Fischer, G. H. (1973). The linear logistic test model as an instrument in educational research. <i>Acta Psychologica, 37</i>(6), 359\u2013374. https://doi.org/10.1016/0001-6918(73)90003-6",
    rost = "Rost, J. (1990). Rasch models in latent classes: An integration of two approaches to item analysis. <i>Applied Psychological Measurement, 14</i>(3), 271\u2013282. https://doi.org/10.1177/014662169001400305",
    nylund = "Nylund, K. L., Asparouhov, T., & Muth\u00e9n, B. O. (2007). Deciding on the number of classes in latent class analysis and growth mixture modeling: A Monte Carlo simulation study. <i>Structural Equation Modeling, 14</i>(4), 535\u2013569. https://doi.org/10.1080/10705510701575396",
    weiss = "Weiss, D. J., & Kingsbury, G. G. (1984). Application of computerized adaptive testing to educational problems. <i>Journal of Educational Measurement, 21</i>(4), 361\u2013375. https://doi.org/10.1111/j.1745-3984.1984.tb01040.x",
    chalmers2018 = "Chalmers, R. P. (2018). Model-based measures for detecting and quantifying response bias. <i>Psychometrika, 83</i>(3), 696–732. https://doi.org/10.1007/s11336-018-9626-9",
    yanMst = "Yan, D., von Davier, A. A., & Lewis, C. (Eds.). (2014). <i>Computerized multistage testing: Theory and applications</i>. CRC Press.",
    burnham = "Burnham, K. P., & Anderson, D. R. (2004). Multimodel inference: Understanding AIC and BIC in model selection. <i>Sociological Methods &amp; Research, 33</i>(2), 261\u2013304. https://doi.org/10.1177/0049124104268644"
)
.apaRefs <- function(keys) {
    keys <- unique(keys[keys %in% names(.APA_REFS)])
    if (length(keys) == 0) return("")
    txt <- vapply(.APA_REFS[keys], function(x) x, "")
    txt <- txt[order(gsub("<[^>]+>", "", txt))]
    paste0('<div style="font-weight:bold; margin:14px 0 6px 0;">참고문헌</div>',
        paste0('<p style="padding-left:2em; text-indent:-2em; margin:0 0 4px 0; font-size:11pt;">', txt, '</p>', collapse = ""))
}

# 표·그림 번호 붙이기
.apaCounter <- function(start = 1) {
    e <- new.env(); e$t <- start - 1; e$f <- start - 1
    e$tab <- function() { e$t <- e$t + 1; paste0("표 ", e$t) }
    e$fig <- function() { e$f <- e$f + 1; paste0("그림 ", e$f) }
    e
}

# ---------------------------------------------------------------- 적합도 판단 문구
.apaFitWord <- function(rmsea, srmsr = NA) {
    if (is.na(rmsea)) return("")
    good <- rmsea <= .05 && (is.na(srmsr) || srmsr <= .05)
    ok <- rmsea <= .08 && (is.na(srmsr) || srmsr <= .08)
    if (good) "양호하였다" else if (ok) "수용할 만한 수준이었다" else "좋지 않았다"
}
.apaAword <- function(a) {   # Baker(2001), 로지스틱 척도
    cut(a, c(-Inf, 0, .35, .65, 1.35, 1.70, Inf), right = FALSE,
        labels = c("음수", "매우 낮음", "낮음", "보통", "높음", "매우 높음"))
}

# ---------------------------------------------------------------- 그림
.apaGgTheme <- function() {
    ggplot2::theme_classic(base_size = 12) +
        ggplot2::theme(
            text = ggplot2::element_text(colour = "black"),
            axis.text = ggplot2::element_text(colour = "black", size = 10),
            axis.line = ggplot2::element_line(colour = "black", linewidth = 0.5),
            axis.ticks = ggplot2::element_line(colour = "black"),
            plot.title = ggplot2::element_text(face = "bold", size = 12, hjust = 0, margin = ggplot2::margin(b = 2)),
            plot.subtitle = ggplot2::element_text(face = "italic", size = 12, hjust = 0, margin = ggplot2::margin(b = 8)),
            plot.title.position = "plot",
            legend.position = "bottom", legend.title = ggplot2::element_blank(),
            legend.key = ggplot2::element_blank(), legend.background = ggplot2::element_blank(),
            strip.background = ggplot2::element_blank(), strip.text = ggplot2::element_text(face = "plain", size = 11),
            panel.grid = ggplot2::element_blank(),
            plot.margin = ggplot2::margin(8, 12, 8, 8))
}

# jmvtools는 Group의 visible 식을 생성 코드에 넣지 않으므로, 논문용 결과 묶음은 옵션에 따라 직접 숨긴다
# Group의 visible은 하위 항목이 하나라도 보이면 TRUE이므로(jmvcore), 끌 때는 하위 항목도 모두 숨긴다
.apaVis <- function(self) try({
    r <- self$results$apa
    if (is.null(r)) return(invisible())
    on <- isTRUE(self$options$apaOut)
    r$setVisible(on)
    if (!on) for (it in r$items) it$setVisible(FALSE)
}, silent = TRUE)

# 진단 기록: %TEMP%/eduirt_apa_log.txt (실패해도 무시)
.apaLog <- function(...) try({
    f <- file.path(Sys.getenv("TEMP", tempdir()), "eduirt_apa_log.txt")
    cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " ", paste0(...), "
", sep = "", file = f, append = TRUE)
}, silent = TRUE)

# 그림 상태: 기존 그래프 함수 이름(fun)과 그 함수가 쓰는 state, 그리고 번호·제목
.apaFigState <- function(fun, state, num, title, note = NULL) list(fun = fun, state = state, num = num, title = title, note = note)

# 모든 분석 클래스의 private에 넣는 그림 렌더러
.apaPrivate <- list(
    .plotApa = function(image, ggtheme, theme, ...) {
        s <- image$state
        if (is.null(s) || is.null(s$fun)) return(FALSE)
        fun <- private[[s$fun]]
        if (is.null(fun)) return(FALSE)
        # 기존 렌더러는 마지막에 '+ ggtheme'을 붙이므로 APA 테마를 대신 넘긴다(그림 번호·제목은 위 Html 캡션)
        fake <- list(state = s$state, width = image$width, height = image$height)
        fun(fake, ggtheme = .apaGgTheme(), theme = theme, ...)
    },

    # 문항 곡선 겹쳐 그리기(APA: 회색 선, 범례 없음)
    .plotApaIcc = function(image, ggtheme, theme, ...) {
        s <- image$state
        if (is.null(s)) return(FALSE)
        d <- s$d
        p <- ggplot2::ggplot(d, ggplot2::aes(theta, y, group = item)) +
            ggplot2::geom_line(colour = "grey35", linewidth = 0.5) +
            ggplot2::labs(x = expression(theta), y = s$ylab) + ggtheme + ggplot2::theme(legend.position = "none")
        if (isTRUE(s$prob)) p <- p + ggplot2::coord_cartesian(ylim = c(0, 1))
        print(p)
        TRUE
    },

    # 결과 항목 채우기(실패해도 본 분석에 영향을 주지 않음)
    .apaSet = function(tabs = NULL, figs = list(), paras = NULL, refs = character()) {
        r <- self$results$apa
        if (is.null(r)) return()
        if (length(tabs) > 0) r$tabs$setContent(.apaWrap(tabs)) else r$tabs$setVisible(FALSE)
        figs <- Filter(Negate(is.null), figs)
        for (k in 1:2) {
            im <- r[[paste0("fig", k)]]
            cp <- r[[paste0("cap", k)]]
            nt <- r[[paste0("note", k)]]
            if (length(figs) >= k) {
                im$setState(figs[[k]])
                cp$setContent(paste0('<div style="', .APA_FONT, ' font-size:12pt; margin-top:10px;"><b>', figs[[k]]$num,
                    '</b><br><i>', figs[[k]]$title, '</i></div>'))
                if (!is.null(figs[[k]]$note)) nt$setContent(paste0('<div style="', .APA_FONT, ' font-size:11pt; max-width:640px;"><i>주.</i> ', figs[[k]]$note, '</div>'))
                else nt$setVisible(FALSE)
            } else { im$setVisible(FALSE); cp$setVisible(FALSE); nt$setVisible(FALSE) }
        }
        if (length(paras) > 0) r$text$setContent(.apaText(paras, refs = refs)) else r$text$setVisible(FALSE)
    },

    .apaRun = function(builder) {
        o <- self$options
        if (is.null(o$apaOut) || !isTRUE(o$apaOut)) return()
        res <- try(builder(.apaCounter(if (is.null(o$apaNum)) 1 else o$apaNum)), silent = TRUE)
        r0 <- self$results$apa
        # 아무것도 채워지지 않았으면 빈 묶음 대신 까닭을 보여 준다
        if (!inherits(res, "try-error") && !is.null(r0) && !nzchar(r0$tabs$content) && !nzchar(r0$text$content)) {
            r0$tabs$setVisible(TRUE)
            r0$tabs$setContent('<p style="color:#666">변수를 넣고 분석이 끝나면 논문용 결과(표·그림·결과 기술)가 여기에 나타납니다.</p>')
        }
        if (inherits(res, "try-error")) {
            r <- self$results$apa
            if (!is.null(r)) {
                r$tabs$setContent(paste0('<p style="color:#a00">논문용 결과를 만들지 못했습니다: ', .apaEsc(as.character(res)), '</p>'))
                r$fig1$setVisible(FALSE); r$fig2$setVisible(FALSE); r$cap1$setVisible(FALSE); r$cap2$setVisible(FALSE); r$note1$setVisible(FALSE); r$note2$setVisible(FALSE); r$text$setVisible(FALSE)
            }
        }
    }
)

# jamovi 결과 표 → 문자 데이터 프레임(보이는 열만). fmt: 열 이름별 서식 함수 목록(없으면 자동)
.apaFromTable <- function(tb, fmt = list(), drop = character()) {
    df <- try(tb$asDF, silent = TRUE)
    if (inherits(df, "try-error") || is.null(df) || nrow(df) == 0) return(NULL)
    cols <- tb$columns
    keep <- character(); hdr <- character()
    for (cn in names(df)) {
        cc <- cols[[cn]]
        if (cn %in% drop || is.null(cc) || !isTRUE(cc$visible)) next
        if (all(is.na(df[[cn]]))) next
        keep <- c(keep, cn)
        hdr <- c(hdr, if (!is.null(cc$superTitle) && nzchar(cc$superTitle)) paste0(cc$superTitle, " ", cc$title) else cc$title)
    }
    out <- df[, keep, drop = FALSE]
    for (j in seq_along(keep)) {
        cn <- keep[j]; v <- out[[cn]]; cc <- cols[[cn]]
        out[[cn]] <- if (!is.null(fmt[[cn]])) fmt[[cn]](v)
            else if (is.character(v) || is.factor(v)) { v <- as.character(v); ifelse(is.na(v) | v == "NA", "", .apaEsc(v)) }
            else if (grepl("pvalue", paste(cc$format, collapse = ","))) .apaP(v)
            else if (identical(cc$type, "integer")) .apaI(v)
            else .apaN(v, 2)
    }
    out <- as.data.frame(lapply(out, as.character), stringsAsFactors = FALSE)
    attr(out, "header") <- hdr
    out
}

# ---------------------------------------------------------------- 결과 표에서 꺼내기
.apaF3 <- function(v) .apaN(v, 3, FALSE)
.apaF2z <- function(v) .apaN(v, 2, FALSE)
# 표 항목 → APA 표 HTML (행이 없으면 NULL)
.apaTab <- function(cn, tb, title, note = NULL, fmt = list(), drop = character(), header = NULL, maxRows = 60) {
    if (is.null(tb)) return(NULL)
    df <- .apaFromTable(tb, fmt, drop)
    if (is.null(df) || nrow(df) == 0 || ncol(df) < 2) return(NULL)
    if (nrow(df) > maxRows) {
        note <- paste0(if (is.null(note)) "" else paste0(note, " "), "전체 ", nrow(df), "행 중 처음 ", maxRows, "행만 실었다.")
        df <- df[seq_len(maxRows), , drop = FALSE]
    }
    h <- attr(df, "header")
    if (!is.null(header)) for (k in names(header)) if (k %in% names(df)) h[match(k, names(df))] <- header[[k]]
    h <- gsub("\\bp\\b", "<i>p</i>", gsub("\\bdf\\b", "<i>df</i>", h))
    .apaTable(cn$tab(), title, df, h, note = note)
}
.apaDF <- function(tb) { d <- try(tb$asDF, silent = TRUE); if (inherits(d, "try-error") || is.null(d) || nrow(d) == 0) NULL else d }
.apaInfo <- function(tb, name) {
    d <- .apaDF(tb); if (is.null(d)) return(NA_character_)
    k <- which(as.character(d$name) == name)[1]
    if (is.na(k)) NA_character_ else as.character(d$value[k])
}
.apaImgState <- function(im) { s <- try(im$state, silent = TRUE); if (inherits(s, "try-error")) NULL else s }
