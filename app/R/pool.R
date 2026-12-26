# 合併各年檔案（重複橫斷面資料）：每年訪問不同的人、題目大致相同的調查
#
# 不同年度的「變項代號」不可靠（插入新題後題號會往後移），選項代碼也常改變，所以：
#   題目用「題目文字」對應，問卷以外的變項（年齡分組、權數等）用「變項名稱＋選項」對應
#   選項用「選項文字」對應，統一成最近一年的代碼
#   複選題：有的年度「沒選」是空白、有的年度是 0，統一成 0／1（整題都沒有作答的人是遺漏值）
#
# pool_scan(files, years)：files = read_any() 的結果清單 → 對應表（list，每列一個題目）
# pool_merge(files, years, rows)：依選取的對應列合併 → list(dat, meta, map)

POOL_MISS_RE <- "遺漏|跳答|不知道|拒答|不適用|未回答|未作答|無法回答"
# 只有代碼在 90–99、990–999 或負數，且文字是「不知道、拒答、跳答」等，才當作遺漏值
# （「知不知道……」這類題目的「2 = 不知道」是真正的答案）
pool_is_miss <- function(code, txt) (code < 0 | (code >= 90 & code <= 99) | (code >= 990 & code <= 999)) &
  grepl(POOL_MISS_RE, { z <- gsub("\\[[^]]*\\]", "", txt); ifelse(nzchar(trimws(z)), z, txt) })  # 「都沒有收聽[跳答Q46]」是有效的選項

# 背景變項的不同名稱（選項仍要相符才會配對）
pool_alias <- function(n) { n <- tolower(n); n[n == "gender"] <- "sex"; n }
POOL_WT_RE <- "^(w|wt|wr|wgt|weight|weights|權數|加權|加權權數)[0-9_]*$"
POOL_W_LAB <- "各年的題目說明不同，但變項名稱與選項相符（原始檔的說明可能錯位）"

pool_norm <- function(s) {
  s <- sub("^\\s*[A-Za-z]{1,3}[0-9]+(_[0-9]+)*\\s*[.．、:：]\\s*", "", s)
  s <- gsub("[（(][^（）()]*(如|含)[^（）()]*[）)]", "", s)
  s <- gsub("請問|您的|您|承上題|可複選|複選|單選|幾小時|\\[[^]]*\\]", "", s)
  s <- gsub("台", "臺", s, fixed = TRUE)
  s <- tolower(gsub("[[:punct:][:space:]，。、；：？！（）「」－—／＋　]", "", s))
  sub("是$", "", s)
}
pool_sim <- function(a, b) {
  if (!nzchar(a) || !nzchar(b)) return(0)
  if (a == b) return(1)
  # 一邊的文字完整包含另一邊（例如後來補上說明）
  n <- sort(c(nchar(a), nchar(b)))
  if (n[1] >= 8 && (grepl(a, b, fixed = TRUE) || grepl(b, a, fixed = TRUE))) return(max(.75, n[1] / n[2]))
  1 - drop(utils::adist(a, b)) / max(nchar(a), nchar(b))
}
pool_digits <- function(s) paste(regmatches(s, gregexpr("[0-9]+", s))[[1]], collapse = "-")

# 從檔名猜年度：data115_3.sav → 115、survey2023.csv → 2023
pool_guess_year <- function(name, wave = FALSE) {
  m <- regmatches(name, gregexpr("(?<![0-9])(19[0-9]{2}|20[0-9]{2}|1[0-9]{2}|[6-9][0-9])(?![0-9])", name, perl = TRUE))[[1]]
  if (length(m)) return(as.numeric(m[1]))
  # 追蹤資料的檔名常寫波次：TIGPSw1、wave2、第3波、h4
  if (wave) { b <- tools::file_path_sans_ext(name); w <- regmatches(b, regexpr("(?i)(w|wave|第|t)_?[0-9]{1,2}(?![0-9])", b, perl = TRUE)); if (!length(w)) w <- regmatches(b, regexpr("[0-9]{1,2}(?=[a-zA-Z]?$)", b, perl = TRUE)); if (length(w)) return(as.numeric(gsub("[^0-9]", "", w[1]))) }
  NA_real_
}

# 題目前的【標題】（例如「【睡眠品質】請問你過去一個月……」）：另一波只寫標題時，用標題對應
pool_tag <- function(lb) { m <- regmatches(lb, regexpr("【[^】]+】", lb)); if (length(m)) pool_norm(gsub("[【】]", "", m)) else "" }
pool_prep <- function(x) {
  d <- x$dat; m <- x$meta; vs <- names(d)
  out <- lapply(vs, function(v) {
    z <- d[[v]]
    if (!is.numeric(z) || all(is.na(z))) return(NULL)
    lb <- m$label[[v]] %||% ""
    isq <- grepl("^[QqSs]{1,2}[0-9]+(_[0-9]+)*$", v)
    base <- v; opt <- ""; stem <- lb
    if (isq && grepl("_[0-9]+$", v)) {
      # 複選題的選項：「題目(01)選項」或「題目？（複選）-選項」
      o1 <- regmatches(lb, regexpr("[(（][0-9]{2}[)）]\\s*.+$", lb))
      if (length(o1)) { opt <- sub("^[(（][0-9]{2}[)）]\\s*", "", o1); stem <- substr(lb, 1, nchar(lb) - nchar(o1)) }
      else if (grepl("[？?)）]\\s*[-－]\\s*[^-－]+", lb)) {
        p <- regexpr("[？?)）]\\s*[-－]\\s*", lb); e <- p + attr(p, "match.length")
        opt <- substr(lb, e, nchar(lb)); stem <- substr(lb, 1, p)
      } else if (grepl("[？?]\\s*[^？?]*[^？?[:space:]）)]", lb)) {
        p <- max(gregexpr("[？?]", lb)[[1]]); opt <- substr(lb, p + 1, nchar(lb)); stem <- substr(lb, 1, p)
      }
      if (nzchar(opt)) base <- sub("_[0-9]+$", "", v)
    }
    # 題號式的名稱（v3、a12、b5_1）各檔的編號常不同，題目文字才可靠，不能用名稱對應
    st <- pool_norm(sub("^\\s*[0-9]+(-[0-9]+)?[.．、:：[:space:]]\\s*", "", stem)); qn <- grepl("^[A-Za-z]{1,3}[0-9]+[A-Za-z0-9_]*$", v) && !grepl("_text$", v, ignore.case = TRUE) && !grepl(POOL_WT_RE, v, ignore.case = TRUE) && nchar(st) >= 3 && st != tolower(v)
    data.frame(var = v, cls = if (isq || qn) "q" else "d", base = base, stem = st, opt = pool_norm(opt),
               item = if (nzchar(opt)) as.numeric(sub("^.*_", "", v)) else NA, text = trimws(lb), miss = "", alt = pool_tag(lb), stringsAsFactors = FALSE)
  })
  info <- do.call(rbind, out)
  info$alt[info$alt %in% info$alt[duplicated(info$alt)]] <- ""
  # 開放填答的題目：原題只有 94（填寫）、96（不知道），真正的數值在「代號_94_text」→ 改用數值那一欄
  for (v in info$var) {
    s <- vs[tolower(vs) == tolower(paste0(v, "_94_text"))]
    if (!length(s) || !is.numeric(d[[s[1]]])) next
    u <- unique(stats::na.omit(d[[v]]))
    if (!length(u) || !all(u %in% 90:99)) next
    vl <- m$vlab[[v]]; k <- info$var == v
    mc <- if (length(vl)) vl[pool_is_miss(vl, names(vl))] else numeric()
    info <- info[info$var != s[1], ]; k <- info$var == v
    info$var[k] <- s[1]; info$miss[k] <- paste(mc, collapse = ",")
  }
  nov <- !nzchar(info$stem); info$stem[nov] <- tolower(info$var[nov])
  info
}

# 兩組選項文字的相符比例（以較少的一組為分母；遺漏類不計）；有一邊沒有選項文字時為 NA
pool_vsim <- function(a, b) {
  f <- function(v) if (!length(v)) character() else unique(pool_vnorm(names(v)[!pool_is_miss(v, names(v))]))
  a <- f(a); b <- f(b)
  if (!length(a) || !length(b)) return(NA_real_)
  length(intersect(a, b)) / min(length(a), length(b))
}
pool_vnorm <- function(s) {
  s <- gsub("\\[[^]]*\\]|[（(][^（）()]*(例如|不包含|不含)[^（）()]*[）)]", "", s)
  tolower(gsub("[[:punct:][:space:]，。、；：？！（）「」－—／＋　]", "", gsub("台", "臺", s, fixed = TRUE)))
}

pool_scan <- function(files, years) {
  K <- length(files); inf <- lapply(files, pool_prep)
  G <- list()   # 每個題組：cls、stems、bases（各檔的題號）、rows（選項列：opts、vars）
  vl <- function(f, v) files[[f]]$meta$vlab[[v]]
  add_group <- function(f, sub) list(cls = sub$cls[1], stems = sub$stem[1], alts = setdiff(sub$alt[1], ""), bases = replace(rep(NA_character_, K), f, sub$base[1]), sim = 1,
    rows = lapply(seq_len(nrow(sub)), function(i) list(opts = sub$opt[i], vars = replace(rep(NA_character_, K), f, sub$var[i]), sim = 1)))
  # 把題組 sub 併進既有題組 g：選項先比完全相同，再比相近（數字必須相同，避免「3萬–4萬」對到「4萬–5萬」）
  join <- function(g, f, sub, sim) {
    g$stems <- unique(c(g$stems, sub$stem[1])); g$alts <- setdiff(unique(c(g$alts, sub$alt[1])), ""); g$bases[f] <- sub$base[1]; g$sim <- min(g$sim, sim)
    left <- seq_len(nrow(sub))
    for (pass in 1:2) for (i in left) {
      free <- which(vapply(g$rows, function(r) is.na(r$vars[f]), NA))
      if (!length(free)) break
      s <- vapply(free, function(j) max(vapply(g$rows[[j]]$opts, function(o) {
        if (!nzchar(o) && !nzchar(sub$opt[i])) 1 else if (pool_digits(o) != pool_digits(sub$opt[i])) 0 else pool_sim(o, sub$opt[i]) }, 0)), 0)
      b <- which.max(s)
      if (s[b] >= (if (pass == 1) 1 else .72)) {
        j <- free[b]; g$rows[[j]]$vars[f] <- sub$var[i]; g$rows[[j]]$opts <- unique(c(g$rows[[j]]$opts, sub$opt[i]))
        g$rows[[j]]$sim <- min(g$rows[[j]]$sim, s[b]); left <- setdiff(left, i)
      }
    }
    for (i in left) g$rows[[length(g$rows) + 1]] <- list(opts = sub$opt[i], vars = replace(rep(NA_character_, K), f, sub$var[i]), sim = 1)
    g
  }
  for (f in seq_len(K)) {
    subs <- split(inf[[f]], factor(inf[[f]]$base, levels = unique(inf[[f]]$base)))
    done <- rep(FALSE, length(subs))
    if (length(G)) {
      gf <- function() vapply(G, function(g) is.na(g$bases[f]), NA)
      gcls <- vapply(G, `[[`, "", "cls")
      gnm <- lapply(G, function(g) pool_alias(stats::na.omit(g$bases)))
      gvl <- function(g) { k <- utils::tail(which(!is.na(g$rows[[1]]$vars)), 1); vl(k, g$rows[[1]]$vars[k]) }
      # 第一輪：問卷以外的變項，名稱相同且選項相符
      for (i in seq_along(subs)) if (subs[[i]]$cls[1] == "d") {
        c0 <- which(gf() & gcls == "d" & vapply(gnm, function(n) pool_alias(subs[[i]]$base[1]) %in% n, NA))
        if (!length(c0)) next
        for (cj in c0) {
          g <- G[[cj]]; vs <- pool_vsim(gvl(g), vl(f, subs[[i]]$var[1])); same <- subs[[i]]$stem[1] %in% g$stems
          if ((is.na(vs) && (same || (!length(gvl(g)) && !length(vl(f, subs[[i]]$var[1]))))) || isTRUE(vs >= .5)) {
            G[[cj]] <- join(g, f, subs[[i]], if (same) 1 else -1); done[i] <- TRUE; break
          }
        }
      }
      # 第二輪：題目文字完全相同；第三輪：相近
      for (pass in 1:2) {
        cand <- list()
        for (i in which(!done)) {
          fr <- which(gf() & gcls == subs[[i]]$cls[1]); if (!length(fr)) next
          s <- if (pass == 1) vapply(fr, function(j) as.numeric(subs[[i]]$stem[1] %in% G[[j]]$stems), 0)
               else vapply(fr, function(j) max(vapply(G[[j]]$stems, pool_sim, 0, b = subs[[i]]$stem[1]), if (subs[[i]]$stem[1] %in% G[[j]]$alts || (nzchar(subs[[i]]$alt[1]) && subs[[i]]$alt[1] %in% c(G[[j]]$stems, G[[j]]$alts))) .9 else 0), 0)
          for (k in which(s >= (if (pass == 1) 1 else .72))) {
            j <- fr[k]; multi <- nrow(subs[[i]]) > 1 || length(G[[j]]$rows) > 1
            vs <- if (multi) NA else pool_vsim(gvl(G[[j]]), vl(f, subs[[i]]$var[1]))
            if (!is.na(vs) && vs < .3) next                         # 文字相同但選項完全不同：標籤可能錯位，不對應
            if (pass == 2 && multi != (nrow(subs[[i]]) > 1 && length(G[[j]]$rows) > 1)) next
            cand[[length(cand) + 1]] <- c(i, j, s[k], if (is.na(vs)) .5 else vs)
          }
        }
        if (length(cand)) {
          cand <- do.call(rbind, cand); cand <- cand[order(-cand[, 3], -cand[, 4], cand[, 1]), , drop = FALSE]
          for (r in seq_len(nrow(cand))) {
            i <- cand[r, 1]; j <- cand[r, 2]
            if (done[i] || !is.na(G[[j]]$bases[f])) next
            G[[j]] <- join(G[[j]], f, subs[[i]], cand[r, 3]); done[i] <- TRUE
          }
        }
      }
    }
    for (i in which(!done)) G[[length(G) + 1]] <- add_group(f, subs[[i]])
  }
  # 題號順序：同一份問卷改版時題目順序大多不變，順序跳開的對應要請使用者確認
  qn <- function(b) suppressWarnings(as.numeric(sub("^[QqSs]+([0-9]+).*$", "\\1", b)))
  odd <- rep(FALSE, length(G))
  for (f in seq_len(K)[-1]) {
    s <- which(vapply(G, function(g) g$cls == "q" && !is.na(g$bases[1]) && !is.na(g$bases[f]) &&
                        tolower(substr(g$bases[1], 1, 1)) == "q" && tolower(substr(g$bases[f], 1, 1)) == "q", NA))
    if (length(s) < 4) next
    a <- vapply(G[s], function(g) qn(g$bases[1]), 0); b <- vapply(G[s], function(g) qn(g$bases[f]), 0)
    o <- order(a, b); keep <- pool_lis(b[o]); odd[s[o[-keep]]] <- TRUE
  }
  rows <- list()
  for (gi in seq_along(G)) for (r in G[[gi]]$rows) {
    g <- G[[gi]]; z <- list(vars = r$vars, base = g$bases, multi = nzchar(r$opts[1]), sim = min(g$sim, r$sim), odd = odd[gi], cls = g$cls)
    rows[[length(rows) + 1]] <- pool_row(z, files, years, inf)
  }
  rows
}

# 最長遞增子序列（回傳位置）
pool_lis <- function(x) {
  n <- length(x); L <- rep(1, n); P <- rep(NA_integer_, n)
  for (i in seq_len(n)[-1]) for (j in seq_len(i - 1)) if (x[j] <= x[i] && L[j] + 1 > L[i]) { L[i] <- L[j] + 1; P[i] <- j }
  k <- which.max(L); out <- integer()
  while (!is.na(k)) { out <- c(k, out); k <- P[k] }
  out
}

# 一列對應：決定名稱、標籤、選項代碼的換算與需要提醒的事
pool_row <- function(z, files, years, inf = NULL) {
  K <- length(files); has <- which(!is.na(z$vars)); last <- utils::tail(has, 1)
  txt <- vapply(seq_len(K), function(f) if (is.na(z$vars[f])) "" else files[[f]]$meta$label[[z$vars[f]]] %||% "", "")
  lb <- txt[last]
  if (z$cls == "d") { t <- table(txt[has][nzchar(txt[has])]); if (length(t)) lb <- { mx <- names(t)[t == max(t)]; txt[has][txt[has] %in% mx][1] } }
  lb <- sub("^\\s*\\[[A-Za-z0-9_]+\\]\\s*", "", lb)
  z$label <- trimws(gsub("[（(](可?複選|單選)[）)]|^\\s*[A-Za-z]{1,3}[0-9]+(_[0-9]+)*\\s*[.．]\\s*", "", lb))
  z$label <- trimws(sub("^\\s*[0-9]+(-[0-9]+)?[.．、:：[:space:]]\\s*", "", z$label)); z$label <- trimws(sub("^(請問)?(您的|您)?(是否)?", "\\3", z$label))
  z$label <- sub("^是(民國|西元)", "\\1", z$label); if (nchar(z$label) <= 15) z$label <- trimws(sub("[？?]\\s*$", "", z$label))
  if (!nzchar(z$label)) z$label <- z$vars[last]
  nm <- sub("_94_text$", "", z$vars[last]); z$name <- nm
  z$n_years <- length(has); warn <- character(); info <- character()
  vls <- lapply(seq_len(K), function(f) if (is.na(z$vars[f])) NULL else files[[f]]$meta$vlab[[z$vars[f]]])
  z$maps <- vector("list", K); z$vlab <- NULL; z$miss <- rep(list(numeric()), K); z$kind <- "num"
  if (z$multi) {
    z$kind <- "multi"; z$vlab <- c("無" = 0, "有" = 1)
  } else {
    # 有實質選項文字的年度（只標示「不知道」的數值題不算）
    lab_f <- has[vapply(has, function(f) { v <- vls[[f]]; length(v) > 0 && any(!pool_is_miss(v, names(v))) }, NA)]
    mc <- unique(unlist(lapply(has, function(f) { v <- vls[[f]]; v[pool_is_miss(v, names(v))] })))
    extra <- unique(unlist(lapply(has, function(f) { i <- inf[[f]]; if (is.null(i)) return(NULL); s <- i$miss[i$var == z$vars[f]]; if (length(s) && nzchar(s)) as.numeric(strsplit(s, ",")[[1]]) })))
    for (f in has) {
      v <- vls[[f]]; own <- if (length(v)) v[pool_is_miss(v, names(v))] else numeric()
      if (!length(v) && !grepl("出生|年齡|歲", z$label)) {
        # 這一年沒有選項文字：借用其他年度「不知道、拒答」的代碼（出生年、年齡除外，96 可能是真的數值）
        x <- files[[f]]$dat[[z$vars[f]]]; own <- intersect(unique(x), c(mc, extra)); own <- own[!is.na(own)]
        # 這一年是「_94_text」數值欄，本來就不含代碼
        if (grepl("_94_text$", z$vars[f])) own <- numeric()
        if (length(own)) info <- c(info, sprintf("%s的 %s 沒有選項文字，依其他年度當作「不知道」（%d 人）", pool_yl(years[f]), paste(own, collapse = "、"), sum(x %in% own)))
      }
      z$miss[[f]] <- as.numeric(own)
    }
    if (length(lab_f)) {
      # 以最近一個有選項文字的年度為準
      ref <- utils::tail(lab_f, 1); cn <- vls[[ref]]; cn <- cn[!pool_is_miss(cn, names(cn))]
      names(cn) <- trimws(gsub("\\[[^]]*\\]", "", names(cn)))
      z$kind <- "code"
      for (f in rev(lab_f)) {
        v <- vls[[f]]; v <- v[!pool_is_miss(v, names(v))]
        if (!length(v)) next
        vn <- pool_vnorm(names(v)); to <- unname(cn[match(vn, pool_vnorm(names(cn)))])
        for (i in which(is.na(to))) {
          free <- setdiff(seq_along(cn), match(to, cn))
          free <- free[vapply(free, function(j) pool_digits(vn[i]) == pool_digits(pool_vnorm(names(cn)[j])), NA)]
          s <- vapply(free, function(j) pool_sim(vn[i], pool_vnorm(names(cn)[j])), 0)
          if (length(s) && max(s) >= .8) to[i] <- unname(cn[free[which.max(s)]])
        }
        # 代碼相同、文字大半相同（例如「OTT TV」改成「OTT TV／FAST TV」）
        for (i in which(is.na(to))) { j <- which(cn == v[i])
          if (length(j) && !cn[j[1]] %in% to && pool_digits(vn[i]) == pool_digits(names(cn)[j[1]]) && pool_sim(vn[i], pool_vnorm(names(cn)[j[1]])) >= .55) {
            to[i] <- unname(cn[j[1]]); info <- c(info, sprintf("「%s」與「%s」視為同一個選項", names(v)[i], names(cn)[j[1]])) } }
        nw <- which(is.na(to))
        for (i in nw) {
          code <- unname(v[i]); if (code %in% cn) code <- max(c(cn[cn < 90], 0)) + 1
          cn <- c(cn, stats::setNames(code, trimws(gsub("\\[[^]]*\\]", "", names(v)[i])))); to[i] <- code
        }
        x <- files[[f]]$dat[[z$vars[f]]]
        used <- nw[unname(v[nw]) %in% x]
        if (length(used)) warn <- c(warn, sprintf("%s有其他年度沒有的選項：%s", pool_yl(years[f]), paste(names(v)[used], collapse = "、")))
        z$maps[[f]] <- list(from = unname(v), to = to)
        if (any(unname(v) != to)) z$recoded <- TRUE
      }
      z$vlab <- sort(cn)
      # 其他年度有、這一年沒有的選項
      for (f in lab_f) { ab <- setdiff(cn, z$maps[[f]]$to)
        us <- ab[vapply(ab, function(cc) any(vapply(setdiff(lab_f, f), function(h) { m <- z$maps[[h]]; k <- m$from[m$to == cc]; length(k) > 0 && any(files[[h]]$dat[[z$vars[h]]] %in% k) }, NA)), NA)]
        if (length(us) && !any(grepl("沒有的選項", warn))) warn <- c(warn, sprintf("%s沒有這些選項：%s", pool_yl(years[f]), paste(names(cn)[match(us, cn)], collapse = "、"))) }
      nol <- setdiff(has, lab_f)
      if (length(nol)) info <- c(info, sprintf("%s沒有選項文字，直接沿用原本的代碼", paste(pool_yl(years[nol]), collapse = "、")))
      if (isTRUE(z$recoded)) info <- c(info, "選項代碼不同，已依選項文字統一")
    }
  }
  if (z$sim < 0) warn <- c(POOL_W_LAB, warn)
  else if (z$sim < 1) warn <- c("各年的題目文字略有不同", warn)
  if (isTRUE(z$odd)) warn <- c(warn, "題號順序和其他題不一致，請對照問卷")
  z$texts <- txt; z$warn <- unique(warn); z$info <- unique(info)
  # 權數與背景變項：名稱、選項都相符，只有說明文字不同 → 先勾選，但仍列在「需要你確認」
  z$auto <- z$cls == "d" && z$n_years == K && identical(z$warn, POOL_W_LAB)
  z$weight <- any(grepl(POOL_WT_RE, z$vars[has], ignore.case = TRUE))
  z$status <- if (z$n_years < K) "part" else if (length(z$warn)) "check" else "ok"
  z
}

# 合併：rows 為選取的列；回傳資料、標籤與對應表
pool_merge <- function(files, years, rows, ids = NULL) {
  K <- length(files); ns <- vapply(files, function(x) nrow(x$dat), 0L)
  yv <- if (all(years < 60)) "波次" else "年度"; yt <- gsub(" ", "", pool_yl(years)); dat <- list(); label <- list(); vlab <- list(); map <- list()
  dat[[yv]] <- rep(as.numeric(years), ns); label[[yv]] <- yv; vlab[[yv]] <- stats::setNames(as.numeric(years), yt)
  used <- yv
  # 追蹤資料：個體代號（各檔的代號變項名稱可以不同）
  if (!is.null(ids)) {
    dat[["個體代號"]] <- pool_num_id(unlist(lapply(seq_len(K), function(f) pool_id(files[[f]]$dat[[ids[f]]])))); label[["個體代號"]] <- "個體代號"; used <- c(used, "個體代號")
    for (f in seq_len(K)) rows <- Filter(function(r) !identical(r$vars[f], ids[[f]]), rows)
  }
  for (r in rows) {
    nm <- r$name; k <- 2
    while (tolower(nm) %in% tolower(used)) { nm <- paste0(r$name, "_", k); k <- k + 1 }
    used <- c(used, nm)
    col <- unlist(lapply(seq_len(K), function(f) {
      v <- r$vars[f]; if (is.na(v)) return(rep(NA_real_, ns[f]))
      x <- as.numeric(files[[f]]$dat[[v]])
      if (r$kind == "multi") return(pool_multi(files[[f]], v))
      x[x %in% r$miss[[f]]] <- NA
      m <- r$maps[[f]]
      if (!is.null(m)) { i <- match(x, m$from); x[!is.na(i)] <- m$to[i[!is.na(i)]] }
      x
    }))
    dat[[nm]] <- col; label[[nm]] <- r$label
    if (length(r$vlab)) vlab[[nm]] <- r$vlab
    va <- tapply(!is.na(col), factor(dat[[yv]], levels = years), sum)
    map[[nm]] <- data.frame(合併後 = nm, 題目 = r$label, t(stats::setNames(ifelse(is.na(r$vars), "", r$vars), paste0(yt, "變項"))),
      t(stats::setNames(as.character(va), paste0(yt, "有效人數"))),
      選項 = if (length(r$vlab)) paste(paste0(r$vlab, "=", names(r$vlab)), collapse = "；") else "",
      說明 = paste(c(r$warn, r$info), collapse = "；"), check.names = FALSE, stringsAsFactors = FALSE)
  }
  list(dat = as.data.frame(dat, check.names = FALSE, stringsAsFactors = FALSE), meta = list(label = label, vlab = vlab),
       map = do.call(rbind, unname(map)))
}

# 複選題的一個選項 → 0／1
pool_multi <- function(x, v) {
  z <- as.numeric(x$dat[[v]]); u <- unique(z[!is.na(z)]); vl <- x$meta$vlab[[v]]
  if (all(u %in% c(0, 1, 90:99)) && 0 %in% c(u, vl)) { z[z >= 90] <- NA; return(z) }
  # 有選的人填代碼、沒選的人空白：同一題只要有選任何一個選項，就算有作答
  blk <- names(x$dat)[grepl(paste0("^", sub("_[0-9]+$", "", v), "_[0-9]+$"), names(x$dat)) & vapply(x$dat, is.numeric, NA)]
  ans <- rowSums(!is.na(x$dat[, blk, drop = FALSE])) > 0
  ifelse(!ans, NA, as.numeric(!is.na(z)))
}


# ---- 同一批人的各波檔案（追蹤資料） ----
pool_yl <- function(y) ifelse(y < 60, sprintf("第 %s 波", y), sprintf("%s 年", y))
# 代號統一成文字：去掉空白；數值不用科學記號（1e+05 → 100000）
pool_id <- function(x) { z <- if (is.numeric(x)) ifelse(is.na(x), NA, format(x, scientific = FALSE, trim = TRUE, digits = 15)) else trimws(as.character(x)); z[!nzchar(z)] <- NA; z }
pool_num_id <- function(z) { n <- suppressWarnings(as.numeric(z)); if (!any(is.na(n) & !is.na(z)) && !any(grepl("^0[0-9]", z)) && all(abs(n) < 1e15, na.rm = TRUE)) n else z }
POOL_ID_RE <- "(^|_)(id|pid|sid|uid|caseid)$|^id|_id$|編號|代號|代碼|序號"
# 每個檔案可能的代號變項：幾乎沒有遺漏、每列不同
pool_id_cand <- function(x) {
  v <- names(x$dat); k <- vapply(v, function(n) { z <- x$dat[[n]]; m <- z[!is.na(z)]; length(m) >= .98 * length(z) && length(m) > 1 && !anyDuplicated(m) && !(is.numeric(m) && any(m != round(m))) }, NA); v[k]
}
# 猜代號：各檔重疊人數最多的組合，重疊相同時優先選名稱像代號的
pool_guess_id <- function(files) {
  K <- length(files); cd <- lapply(files, pool_id_cand); if (any(lengths(cd) == 0)) return(rep(NA_character_, K))
  nm <- function(f, v) grepl(POOL_ID_RE, paste(tolower(v)), ignore.case = TRUE) || grepl("編號|代號", files[[f]]$meta$label[[v]] %||% "")
  val <- lapply(seq_len(K), function(f) stats::setNames(lapply(cd[[f]], function(v) pool_id(files[[f]]$dat[[v]])), cd[[f]]))
  # 1、2、3…的流水號各檔都會重疊，不能當作同一批人的證據
  ser <- lapply(val, function(L) vapply(L, function(z) { n <- suppressWarnings(as.numeric(z)); !anyNA(n) && min(n) == 1 && max(n) == length(n) }, NA)); best <- NULL
  for (a in cd[[1]]) { pick <- a; sc <- nm(1, a) * .05 - ser[[1]][[a]] * .5
    for (f in seq_len(K)[-1]) { s <- vapply(cd[[f]], function(v) mean(val[[f]][[v]] %in% val[[1]][[a]]) + .05 * nm(f, v) + .03 * (tolower(v) == tolower(a)) - .5 * ser[[f]][[v]], 0); pick <- c(pick, cd[[f]][which.max(s)]); sc <- sc + max(s) }
    if (is.null(best) || sc > best$sc) best <- list(sc = sc, pick = pick) }
  best$pick
}
# 檢查代號：每檔的有效人數、重複、重疊；同一波分成兩個檔案（人不重複）時視為合法
pool_check_id <- function(files, years, ids) {
  z <- lapply(seq_along(files), function(f) { v <- pool_id(files[[f]]$dat[[ids[f]]]); v[!is.na(v)] }); uy <- sort(unique(years)); w <- lapply(uy, function(y) unlist(z[years == y]))
  dup <- which(vapply(w, anyDuplicated, 0L) > 0); tb <- table(unlist(lapply(w, unique)))
  list(dup = uy[dup], n = length(tb), waves = table(factor(tb, seq_along(uy))), both = mean(tb >= 2), prev = vapply(seq_along(uy)[-1], function(t) sum(w[[t]] %in% w[[t - 1]]), 0))
}
# 同一波的兩個檔案上下相接：變項名稱與題目文字都相同才視為同一題，其餘各自保留
pool_stack <- function(a, b, ida, idb) {
  for (v in setdiff(intersect(names(a$dat), names(b$dat)), idb)) if (!identical(pool_norm(a$meta$label[[v]] %||% ""), pool_norm(b$meta$label[[v]] %||% "")) || is.numeric(a$dat[[v]]) != is.numeric(b$dat[[v]])) {
    n <- paste0(v, "_b"); names(b$dat)[names(b$dat) == v] <- n; b$meta$label[[n]] <- b$meta$label[[v]]; b$meta$vlab[[n]] <- b$meta$vlab[[v]] }
  if (idb != ida) names(b$dat)[names(b$dat) == idb] <- ida
  a$dat[[ida]] <- pool_id(a$dat[[ida]]); b$dat[[ida]] <- pool_id(b$dat[[ida]]); all <- union(names(a$dat), names(b$dat)); ex <- function(x) { for (v in setdiff(all, names(x$dat))) x$dat[[v]] <- NA; x$dat[all] }
  m <- a$meta; for (k in c("label", "vlab")) for (v in setdiff(names(b$meta[[k]]), names(m[[k]]))) m[[k]][[v]] <- b$meta[[k]][[v]]
  list(dat = rbind(ex(a), ex(b)), meta = m)
}
# 不該隨時間改變的變項（性別）在同一個代號下是否一致：不一致多半表示代號只是流水號，不是同一批人
pool_sex_agree <- function(x) {
  v <- names(x$meta$label)[grepl("性別", unlist(x$meta$label)) | pool_alias(names(x$meta$label)) == "sex"]; if (!length(v)) return(NULL); v <- v[1]
  k <- !is.na(x$dat[[v]]) & !is.na(x$dat[["個體代號"]]); g <- split(x$dat[[v]][k], x$dat[["個體代號"]][k]); g <- g[lengths(g) >= 2]; if (length(g) < 20) return(NULL)
  mean(vapply(g, function(z) length(unique(z)) == 1, NA))
}
