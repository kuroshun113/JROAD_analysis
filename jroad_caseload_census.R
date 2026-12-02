## =============================================================================
## JROAD-DPC caseload研究: 在院患者数(census)ベースのcaseload作成
##
## 定義
##   CL_jt : 日 t に施設 j に心不全で入院している患者数(在院患者数)
##   w_i   : min(W_MAX, 症例 i の在院日数)   ※在院日数は入院日と退院日を両方数える
##
##   CL_mean (主解析)  = Σ_{t = 入院日}^{入院日 + w_i - 1} CL_jt ÷ w_i ÷ 循環器内科医師数
##   CL_sum  (感度分析) = Σ_{t = 入院日}^{入院日 + w_i - 1} CL_jt ÷ 循環器内科医師数
##   医師数は入院年度(4月始まり)の施設 j の値。EXCLUDE_SELF = TRUE で本人を除く
##
## within-between 分解(CL_mean と CL_sum の両方に対して作成)
##   <変数>_fac    : 施設の全期間平均            (施設間の差)
##   <変数>_year   : 施設・年度平均 − 施設平均     (年度による変動)
##   <変数>_within : 症例の値 − 施設・年度平均     (施設・年度内の偏差) ← 主曝露
##   <変数>_within_z : _within を SD で割ったもの (1SD あたりの効果を出すため)
##   ※分解は「解析に使う集団」で計算する必要がある。最終的な解析コホートを
##     確定したら、Step 11 の関数 decompose_wb() をコホートに対してかけ直すこと
##
## 研究期間の端の census について(DATA_BASIS で切り替え)
##   DPC データは「退院日」で抽出されていることが多い。抽出の基準によって
##   census が不完全になる日が変わる:
##     "discharge" (退院日が研究期間内の症例を抽出):
##        日 t >= STUDY_START の census は完全(その日に在院していた人は全員
##        t 以降に退院しているのでデータに含まれる)。
##        研究終了間際は「期間内に入院し、期間後に退院した人」がいないため過小。
##        また STUDY_START より前の日は過小。
##     "admission" (入院日が研究期間内の症例を抽出):
##        研究開始直後は「開始前に入院した人」がいないため過小。終了間際は完全。
##   → ウインドウが不完全な日にかかる症例に flag_incomplete を付ける
##
## 必要パッケージ: data.table のみ (R 4.0 以上)
## =============================================================================

## suppressPackageStartupMessages(): 読み込み時のメッセージを表示しない
suppressPackageStartupMessages(library(data.table))

## -----------------------------------------------------------------------------
## Step 0. 設定
## -----------------------------------------------------------------------------
USE_DUMMY <- TRUE        # 本番データで回すときは FALSE にする

W_MAX <- 7L              # ウインドウの上限日数 (末尾の L は整数型の意味)
CENSUS_INCLUDE_DISCHARGE_DAY <- TRUE
                         # TRUE : 退院日もその日の在院患者として数える(在院日数の数え方と一致)
                         # FALSE: 0時時点の在院(退院日は数えない。同日退院は入院日のみ数える)
EXCLUDE_SELF <- TRUE     # CL_mean / CL_sum から本人を除くか

## as.IDate(): 文字列を data.table の日付型(IDate)に変換する
STUDY_START <- as.IDate("2021-04-01")
STUDY_END   <- as.IDate("2025-03-31")
DATA_BASIS  <- "admission"  # "discharge" or "admission" (冒頭の説明を参照)
                            # ダミーデータは入院日で作っているので "admission"
EDGE_DAYS   <- 30L       # 研究期間の端から何日以内を「census が不完全な可能性がある日」とするか
                         # 目安: 在院日数の 90〜95 パーセンタイル程度(Step 12 で表示する)

## 入力ファイル(本番用)
## census_population: 心不全で入院した全症例(解析コホートから除外した症例も含める)
INFILE_ADM <- "census_population.csv"
## 施設×年度の循環器内科医師数
INFILE_DOC <- "facility_year_cardiologists.csv"
OUTFILE         <- sprintf("caseload_census_w%d.csv", W_MAX)  # 症例単位の結果
OUTFILE_CENSUS  <- "census_facility_day.csv"                  # 施設×日の CL_jt (図・点検用)
OUTFILE_ISSUES  <- "caseload_data_issues.csv"                 # 事務局への確認用の一覧

## 列名の対応(左: このスクリプト内の名前、右: 実データの列名)。実データに合わせて書き換える
## c(): 複数の値をまとめてベクトルにする (ここでは名前付きベクトル)
COLMAP_ADM <- c(fac_id   = "fac_id",      # 施設ID
                pt_id    = "pt_id",       # 患者ID(施設内)
                adm_date = "adm_date",    # 入院年月日
                dis_date = "dis_date")    # 退院年月日
COLMAP_DOC <- c(fac_id   = "fac_id",
                fy       = "fy",                # 年度(4月始まり、例: 2021)
                n_cardio = "cardio_med_dr_j")   # 循環器内科医師数

stopifnot("DATA_BASIS は 'discharge' か 'admission'" = DATA_BASIS %in% c("discharge", "admission"))

## 日付変換用の自作関数
##   "20210401" / 20210401 / "2021-04-01" / "2021/04/01" / "2021/4/1" のどれでも受け付ける
##   (年・月・日の順であること。MM/DD/YYYY などは NA になるので、実データで要確認)
## function(): 自作の関数を定義する
to_idate <- function(x) {
  x <- trimws(as.character(x))    # trimws(): 前後の空白を除く
  x[x %in% c("", "NA")] <- NA
  ## 区切り文字があるものは「年/月/日」に分けて、月・日を2桁にそろえる("2021/4/1" → "20210401")
  ## grepl(): パターンに一致するかを TRUE/FALSE で返す
  ## tstrsplit(): 文字列を区切り文字で分け、列ごとのリストにする
  has_sep <- !is.na(x) & grepl("[/-]", x)
  if (any(has_sep)) {
    p <- tstrsplit(x[has_sep], "[/-]")
    if (length(p) == 3L) {
      x[has_sep] <- sprintf("%04d%02d%02d",
                            as.integer(p[[1]]), as.integer(p[[2]]), as.integer(p[[3]]))
    } else {
      x[has_sep] <- NA
    }
  }
  x[!grepl("^[0-9]{8}$", x)] <- NA          # 8桁の数字でないものは読めないので NA
  as.IDate(x, format = "%Y%m%d")             # 存在しない日付(2月30日など)も NA になる
}

## -----------------------------------------------------------------------------
## Step 1. データ読み込み
## -----------------------------------------------------------------------------
if (USE_DUMMY) {
  ## 動作確認用のダミーデータ(施設5つ、約4000入院)
  set.seed(20261120)               # set.seed(): 乱数の種を固定し、毎回同じダミーデータにする
  n <- 4000L
  ## data.table(): data.table 形式の表を作る
  ## sample(): 指定した値の中から無作為に選ぶ
  ## sprintf(): 書式を指定して文字列を作る (%02d は2桁ゼロ埋めの整数)
  adm <- data.table(
    fac_id   = sample(sprintf("F%02d", 1:5), n, replace = TRUE),
    pt_id    = sprintf("P%05d", sample(1:3500, n, replace = TRUE)),
    adm_date = STUDY_START + sample(0:as.integer(STUDY_END - STUDY_START), n, replace = TRUE)
  )
  ## := : data.table で列を追加・上書きする演算子
  ## .N : data.table 内で使う「行数」を表す特別な記号
  ## rgeom(): 幾何分布の乱数を作る(ここではダミーの在院日数)
  ## pmin(): 要素ごとに小さいほうをとる
  adm[, dis_date := adm_date + pmin(rgeom(.N, 1 / 18), 120L)]   # 在院日数0〜120日
  ## 本番データと同じく文字列にしておく(to_idate() の動作確認も兼ねる)
  adm[, `:=`(adm_date = format(adm_date, "%Y%m%d"), dis_date = format(dis_date, "%Y/%m/%d"))]
  ## CJ(): 全組み合わせの表を作る(施設 × 年度)
  doc <- CJ(fac_id = sprintf("F%02d", 1:5), fy = 2021:2024)
  doc[, n_cardio := as.numeric(sample(5:25, .N, replace = TRUE))]  # as.numeric(): 数値型に変換する
  doc[fac_id == "F05" & fy == 2023, n_cardio := 0]                 # 医師数0の例(動作確認用)
  doc <- doc[!(fac_id == "F04" & fy == 2024)]                      # 施設・年度の欠落の例(動作確認用)
} else {
  ## fread(): CSV などを高速に読み込む (colClasses で全列を文字列として読む)
  ## 文字列で読むのは、施設ID・患者IDの先頭の 0 が消えたり、日付が勝手に変換されたりするのを防ぐため
  adm <- fread(INFILE_ADM, colClasses = "character")
  ## setnames(): 列名を変更する / unname(): 名前付きベクトルから名前を外す / names(): 名前を取り出す
  setnames(adm, unname(COLMAP_ADM), names(COLMAP_ADM))
  ## with = FALSE: 文字列で指定した列名で列を選ぶ
  adm <- adm[, names(COLMAP_ADM), with = FALSE]

  doc <- fread(INFILE_DOC, colClasses = "character")
  setnames(doc, unname(COLMAP_DOC), names(COLMAP_DOC))
  doc <- doc[, names(COLMAP_DOC), with = FALSE]
  ## `:=`(a = ..., b = ...): 複数の列をまとめて追加・上書きする書き方
  ## as.integer(): 整数型に変換する
  ## n_cardio を integer ではなく numeric にしている理由:
  ##   医師数が常勤換算(例: 非常勤を 0.5 人と数えて 2.5 人)で入っている場合、
  ##   as.integer() だと小数が黙って切り捨てられる(2.5 → 2)。numeric なら整数でも
  ##   小数でもそのまま保持でき、どうせ割り算の分母なので numeric で困ることはない。
  doc[, `:=`(fac_id = trimws(fac_id), fy = as.integer(fy),
             n_cardio = as.numeric(n_cardio))]
}

## 元の文字列を残しておき、「もともと空欄」と「値はあるが日付として読めない」を区別する
adm[, `:=`(adm_raw = adm_date, dis_raw = dis_date)]
adm[, `:=`(fac_id = trimws(fac_id), pt_id = trimws(pt_id),
           adm_date = to_idate(adm_date), dis_date = to_idate(dis_date))]

## 医師数の表で同じ施設・年度が2行以上あると、結合時にどちらか一方が黙って使われる
doc_dup <- doc[, .N, by = .(fac_id, fy)][N > 1]
if (nrow(doc_dup) > 0) { print(doc_dup); stop("医師数の表に同じ施設・年度が複数行あります") }

## -----------------------------------------------------------------------------
## Step 2. データの点検と整理
## -----------------------------------------------------------------------------
issues <- list()   # 事務局に確認する症例をここにためていき、最後に CSV に書き出す

n0 <- nrow(adm)                                              # nrow(): 行数を数える

## 日付の欠測・読めない日付・退院日 < 入院日
## is.na(): 欠測かどうか / %in%: 左の値が右のどれかに一致するか
adm[, date_problem := fcase(
  is.na(adm_raw) | adm_raw %in% c("", "NA") |
    is.na(dis_raw) | dis_raw %in% c("", "NA"),    "date_missing",
  is.na(adm_date) | is.na(dis_date),              "date_unparseable",
  dis_date < adm_date,                            "discharge_before_admission",
  default = NA_character_)]                        # fcase(): 上から順に条件を調べて値を決める
issues$date <- adm[!is.na(date_problem),
                   .(fac_id, pt_id, adm_raw, dis_raw, issue = date_problem)]
n_bad_date <- adm[!is.na(date_problem), .N, keyby = date_problem]
adm <- adm[is.na(date_problem)]

## 同一入院(施設・患者・入院日が同じ)の重複
## 退院日まで同じなら単純な重複行。退院日が違うものはどちらが正しいか分からないので一覧に出す
## uniqueN(): 重複を除いた値の数
dup_conflict <- adm[, .(n_rows = .N, n_dis = uniqueN(dis_date)),
                    by = .(fac_id, pt_id, adm_date)][n_rows > 1]
issues$dup <- adm[dup_conflict[n_dis > 1], on = .(fac_id, pt_id, adm_date),
                  .(fac_id, pt_id, adm_raw, dis_raw, issue = "duplicate_admission_conflicting_discharge")]
## 退院日が違う重複は、遅いほうの退院日を残す(在院を少なく数えないように)。件数は記録しておく
setorder(adm, fac_id, pt_id, adm_date, -dis_date)            # setorder(): 表を並べ替える (- は降順)
n_before_dedup <- nrow(adm)
## unique(): 重複行を除く (by で指定した列の組み合わせが同じ行を重複とみなす。最初の行が残る)
adm <- unique(adm, by = c("fac_id", "pt_id", "adm_date"))
n_dup <- n_before_dedup - nrow(adm)

## cat(): 画面に文字を出力する
cat(sprintf("[Step 2] 読み込み %d 件\n", n0))
if (nrow(n_bad_date) > 0) {
  cat("  日付の問題で除外:\n"); print(n_bad_date)
}
cat(sprintf("  同一入院の重複を除外: %d 件 (うち退院日が食い違う入院: %d 件)\n",
            n_dup, dup_conflict[n_dis > 1, .N]))

## 同じ患者の入院期間が同じ施設で重なっていないか
##   重なっていると、その日の census に同じ人が2回数えられる。
##   転棟・データの分割などが原因のことがあるので、件数を出して事務局に確認する
##   shift(): 1行前(または後)の値を取り出す
setorder(adm, fac_id, pt_id, adm_date)
adm[, prev_dis := shift(dis_date), by = .(fac_id, pt_id)]
n_overlap  <- adm[!is.na(prev_dis) & adm_date <  prev_dis, .N]
n_sameday  <- adm[!is.na(prev_dis) & adm_date == prev_dis, .N]
issues$overlap <- adm[!is.na(prev_dis) & adm_date < prev_dis,
                      .(fac_id, pt_id, adm_raw, dis_raw, issue = "overlaps_previous_stay")]
cat(sprintf("  同じ患者の前回入院と期間が重なる入院: %d 件 / 前回退院日と同日の再入院: %d 件\n",
            n_overlap, n_sameday))
if (CENSUS_INCLUDE_DISCHARGE_DAY && n_sameday > 0)
  cat("    ※同日再入院は、退院日を census に含める設定ではその日だけ2回数えられる\n")
adm[, prev_dis := NULL]                                      # := NULL: 列を削除する

## 研究期間の外の入院・退院(抽出基準と合っているかの確認)
n_adm_before <- adm[adm_date < STUDY_START, .N]
n_adm_after  <- adm[adm_date > STUDY_END, .N]
n_dis_after  <- adm[dis_date > STUDY_END, .N]
cat(sprintf("  研究開始前の入院: %d 件 / 研究終了後の入院: %d 件 / 研究終了後の退院: %d 件\n",
            n_adm_before, n_adm_after, n_dis_after))
if (DATA_BASIS == "discharge" && n_dis_after > 0)
  warning("DATA_BASIS = 'discharge' なのに研究終了後の退院があります。抽出基準を確認してください")
if (DATA_BASIS == "admission" && n_adm_before > 0)
  warning("DATA_BASIS = 'admission' なのに研究開始前の入院があります。抽出基準を確認してください")

cat(sprintf("  解析に使う入院: %d 件\n", nrow(adm)))

## paste(): 文字列をつなげる (sep で区切り文字を指定)
adm[, adm_key := paste(fac_id, pt_id, adm_date, sep = "_")]   # 入院単位のキー

## -----------------------------------------------------------------------------
## Step 3. 施設×日ごとの在院患者数 CL_jt を作る(差分配列 → 累積和)
##   入院日に +1、在院最終日の翌日に -1 を置き、施設ごとに日付順に累積すると
##   その日の在院患者数になる
## -----------------------------------------------------------------------------
if (CENSUS_INCLUDE_DISCHARGE_DAY) {
  adm[, last_day := dis_date]
} else {
  adm[, last_day := pmax(adm_date, dis_date - 1L)]   # pmax(): 要素ごとに大きいほうをとる
}

## .(): data.table 内で list() と同じ意味。選ぶ列・作る列をまとめる
## rbind(): 表を縦につなげる
ev <- rbind(adm[, .(fac_id, date = adm_date,     d =  1L)],
            adm[, .(fac_id, date = last_day + 1L, d = -1L)])
## by = : グループごとに計算する / sum(): 合計する
## 同じ施設・同じ日の +1/-1 を1行にまとめ、その日の純増減にする
ev <- ev[, .(d = sum(d)), by = .(fac_id, date)]

## 施設ごとの全日付カレンダー(入院のない日も 0 として埋める)
## min() / max(): 最小値・最大値
rng <- adm[, .(from = min(adm_date), to = max(last_day) + 1L), by = fac_id]
## seq(): 連続した値を作る(ここでは from から to まで1日刻みの日付)
## as.Date(): 標準の日付型に変換する (seq で日付を扱うため)
cal <- rng[, .(date = as.IDate(seq(as.Date(from), as.Date(to), by = "day"))), by = fac_id]
## X[Y, on = ...]: Y の各行に X を結合する(Y の行をすべて残す左結合)
cal <- ev[cal, on = .(fac_id, date)]
cal[is.na(d), d := 0L]
setorder(cal, fac_id, date)
cal[, census := cumsum(d), by = fac_id]                      # cumsum(): 累積和をとる → CL_jt

## stopifnot(): 条件が成り立たなければエラーで止める(自動チェック)。"説明" = 条件 と書くとエラー文になる
## all(): すべて TRUE かどうか
stopifnot("census が負: 日付処理の誤り" = cal[, all(census >= 0)])
stopifnot("最終日の census が 0 でない" = cal[, .(last = census[.N]), by = fac_id][, all(last == 0)])

## census が完全な日かどうか(冒頭の説明を参照)
if (DATA_BASIS == "discharge") {
  cal[, complete := date >= STUDY_START & date <= STUDY_END - EDGE_DAYS]
} else {
  cal[, complete := date >= STUDY_START + EDGE_DAYS & date <= STUDY_END]
}

## median(): 中央値
cat(sprintf("[Step 3] 施設×日 %d 行。CL_jt の中央値 %.0f (範囲 %d〜%d、census が完全な日のみ: 中央値 %.0f)\n",
            nrow(cal), median(cal$census), min(cal$census), max(cal$census),
            median(cal[complete == TRUE, census])))

## -----------------------------------------------------------------------------
## Step 4. CL_jt の累積和をとる(ウインドウ合計を引き算1回で出すため)
##   Σ_{t=s}^{e} CL_jt = cum(e) - cum(s-1)
##   不完全な日の数も同じ方法で数えておく
## -----------------------------------------------------------------------------
cal[, cum_census     := cumsum(as.numeric(census)), by = fac_id]
cal[, cum_incomplete := cumsum(!complete),          by = fac_id]

## -----------------------------------------------------------------------------
## Step 5. 症例ごとのウインドウを決める
##   在院日数 = 退院日 - 入院日 + 1(入院日と退院日の両方を数える)
##   w_i = min(W_MAX, 在院日数)、範囲 = 入院日 〜 入院日 + w_i - 1
## -----------------------------------------------------------------------------
adm[, los_days   := as.integer(dis_date - adm_date) + 1L]
adm[, w_i        := pmin(W_MAX, los_days)]
adm[, win_start  := adm_date]
adm[, win_end    := adm_date + w_i - 1L]
adm[, start_prev := win_start - 1L]

## -----------------------------------------------------------------------------
## Step 6. ウインドウ内の CL_jt を合計し、本人ぶんを引く
## -----------------------------------------------------------------------------
## X[Y, on = ..., 列 := i.列]: 結合して X に列を書き込む(更新結合)。i. は Y 側の列の意味
adm[cal, on = .(fac_id, win_end = date),
    `:=`(cum_end = i.cum_census, inc_end = i.cum_incomplete)]
adm[cal, on = .(fac_id, start_prev = date),
    `:=`(cum_prev = i.cum_census, inc_prev = i.cum_incomplete)]
## ウインドウ開始が施設カレンダーの初日の場合は前日がないので 0
## (カレンダーは施設の最初の入院日から始まり、その前日の census は 0 なので正しい)
adm[is.na(cum_prev), `:=`(cum_prev = 0, inc_prev = 0L)]

adm[, census_sum := cum_end - cum_prev]
adm[, incomplete_days := inc_end - inc_prev]          # ウインドウ内の不完全な日の数

## 本人がウインドウ内で census に数えられている日数
adm[, self_days := pmax(0L, as.integer(pmin(win_end, last_day) - win_start) + 1L)]
adm[, census_sum_excl := census_sum - self_days]

stopifnot("census_sum に NA" = adm[, all(!is.na(census_sum))],
          "本人を除いた census が負" = adm[, all(census_sum_excl >= 0)])

adm[, c("cum_end", "cum_prev", "inc_end", "inc_prev", "start_prev") := NULL]

## -----------------------------------------------------------------------------
## Step 7. 入院年度の循環器内科医師数を結合する
##   「施設・年度の表にない(結合できない)」と「医師数が 0」は原因が違うので分けて記録する
## -----------------------------------------------------------------------------
## year() / month(): 日付から年・月を取り出す
adm[, fy := year(adm_date) - as.integer(month(adm_date) < 4L)]   # 4月始まりの年度
adm[doc, on = .(fac_id, fy), n_cardio := i.n_cardio]

adm[, doc_status := fcase(is.na(n_cardio), "unmatched",   # 施設・年度の表に存在しない(または空欄)
                          n_cardio <= 0,   "zero",        # 医師数 0 と記録されている
                          default = "ok")]
cat("[Step 7] 医師数の結合結果 (入院数)\n"); print(adm[, .N, keyby = doc_status])

## 事務局への確認用の一覧(施設・年度ごとの該当入院数)
## order(): 並べ替えの順番を返す (-N で件数の多い順)
doc_issues <- adm[doc_status != "ok", .N, by = .(fac_id, fy, doc_status)][order(-N)]
if (nrow(doc_issues) > 0) { cat("  確認が必要な施設・年度:\n"); print(doc_issues) }  # print(): 表などを表示する
issues$doc <- doc_issues[, .(fac_id, pt_id = NA_character_, adm_raw = NA_character_,
                             dis_raw = NA_character_,
                             issue = sprintf("cardiologists_%s_fy%d_n%d", doc_status, fy, N))]

## 0 で割ると Inf や NaN になるので、分母は NA にしておく(元の値は n_cardio に残す)
adm[, n_cardio_denom := fifelse(doc_status == "ok", n_cardio, NA_real_)]  # fifelse(): 高速な ifelse

## -----------------------------------------------------------------------------
## Step 8. caseload を計算する (主解析: CL_mean / 感度分析: CL_sum)
## -----------------------------------------------------------------------------
adm[, census_used := if (EXCLUDE_SELF) census_sum_excl else census_sum]
adm[, CL_mean := census_used / w_i / n_cardio_denom]   # 主解析: 1日あたり平均の在院患者数 ÷ 医師数
adm[, CL_sum  := census_used / n_cardio_denom]         # 感度分析: ウインドウ内合計 ÷ 医師数

## ウインドウが census の不完全な日にかかる症例にフラグ(感度分析で除外する候補)
adm[, flag_incomplete := incomplete_days > 0L]
cat(sprintf("[Step 8] ウインドウが census の不完全な日にかかる入院(flag_incomplete): %d 件 (%.1f%%)\n",
            adm[flag_incomplete == TRUE, .N], 100 * adm[, mean(flag_incomplete)]))

## -----------------------------------------------------------------------------
## Step 9. 検算: 無作為に選んだ症例で、1日ずつ数え上げた値と一致するか確認
## -----------------------------------------------------------------------------
setkey(adm, fac_id)                                  # setkey(): 施設IDで並べ、施設ごとの抽出を速くする
brute_sum <- function(f, s, e) {
  a <- adm[.(f), .(adm_date, last_day)]              # 施設 f の入院だけを取り出す
  days <- seq(as.Date(s), as.Date(e), by = "day")
  ## vapply(): ベクトルの各要素に関数を当て、結果をベクトルで返す(型を指定する版の sapply)
  sum(vapply(days, function(t) a[adm_date <= t & last_day >= t, .N], integer(1)))
}
set.seed(1)
chk <- adm[sample(.N, min(.N, 200L))]
## mapply(): 複数のベクトルを並行して関数に渡し、要素ごとに計算する
chk[, brute := mapply(brute_sum, fac_id, win_start, win_end)]
## all.equal(): 2つの値がほぼ等しいかを調べる / isTRUE(): 結果が TRUE かどうか
stopifnot("検算: 1日ずつ数えた合計と一致しない" = isTRUE(all.equal(chk$brute, chk$census_sum)))
cat(sprintf("[Step 9] 検算OK: %d 症例で1日ずつ数えた合計と一致\n", nrow(chk)))
setorder(adm, fac_id, adm_date, pt_id)

## -----------------------------------------------------------------------------
## Step 10. within-between 分解の関数
##   CL = 施設平均 + (施設・年度平均 − 施設平均) + (症例の値 − 施設・年度平均)
## -----------------------------------------------------------------------------
decompose_wb <- function(dt, var, fac = "fac_id", year = "fy") {
  ## dt  : data.table (この関数は dt に列を直接追加・上書きする)
  ## var : 分解する変数名 (例: "CL_mean")
  ## 戻り値: dt (画面には表示しない)。z 化に使った SD は attr(dt, "<var>_within_sd") に残す
  ## get(): 文字列で指定した名前の列(変数)を取り出す
  ## paste0(): 区切り文字なしで文字列をつなげる
  ## mean(): 平均
  stopifnot(is.data.table(dt), all(c(var, fac, year) %in% names(dt)))
  v_fac    <- paste0(var, "_fac")
  v_facfy  <- paste0(var, "_facfy")
  v_year   <- paste0(var, "_year")
  v_within <- paste0(var, "_within")
  v_wz     <- paste0(var, "_within_z")

  ## 別の集団で計算した古い値が残らないよう、いったん NA で作り直す
  ## (v_fac) := のようにかっこで囲むと、変数に入っている文字列を列名として使う
  dt[, c(v_fac, v_facfy, v_year, v_within, v_wz) := NA_real_]
  dt[!is.na(get(var)), (v_fac)   := mean(get(var)), by = fac]
  dt[!is.na(get(var)), (v_facfy) := mean(get(var)), by = c(fac, year)]
  dt[, (v_year)   := get(v_facfy) - get(v_fac)]
  dt[, (v_within) := get(var) - get(v_facfy)]
  ## sd(): 標準偏差 (na.rm = TRUE で NA を除いて計算)
  s <- dt[, sd(get(v_within), na.rm = TRUE)]
  dt[, (v_wz)     := get(v_within) / s]
  setattr(dt, paste0(var, "_within_sd"), s)          # setattr(): 属性を付ける(コピーを作らない)

  ## 症例が1件しかない施設・年度は within が必ず 0 になり、情報を持たない
  n_single <- dt[!is.na(get(var)), .N, by = c(fac, year)][N == 1L, .N]
  cat(sprintf("  decompose_wb(%s): within の SD = %.4g / 症例1件だけの施設・年度 = %d\n",
              var, s, n_single))
  ## invisible(): 結果を画面に表示せずに返す
  invisible(dt)
}

## -----------------------------------------------------------------------------
## Step 11. 分解を実行する
##   ここでは census 集団全体で計算している(動作確認用)。
##   本番では、解析コホートを確定し caseload を結合した後に、
##   decompose_wb(cohort, "CL_mean"); decompose_wb(cohort, "CL_sum") をかけ直すこと
## -----------------------------------------------------------------------------
cat("[Step 11] within-between 分解\n")
decompose_wb(adm, "CL_mean")   # 主解析
decompose_wb(adm, "CL_sum")    # 感度分析

## 分解が正しいかの確認: 施設平均 + 年度変動 + 施設内偏差 = 元の値
## abs(): 絶対値
for (v in c("CL_mean", "CL_sum")) {
  ok <- adm[!is.na(get(v)),
            all(abs(get(paste0(v, "_fac")) + get(paste0(v, "_year")) +
                    get(paste0(v, "_within")) - get(v)) < 1e-9)]
  stopifnot(ok)
}
cat("  分解OK (施設平均 + 年度変動 + 施設内偏差 = 元の値)\n")

## -----------------------------------------------------------------------------
## Step 12. 結果の要約と保存
## -----------------------------------------------------------------------------
cat("\n[Step 12] w_i の分布\n"); print(adm[, .N, keyby = w_i])   # keyby: グループごとに集計し、その列で並べる
## quantile(): パーセンタイル。EDGE_DAYS がこれより短いと、端の census の過小を見落とす
cat("\n在院日数のパーセンタイル (EDGE_DAYS の目安)\n")
print(quantile(adm$los_days, c(0.5, 0.75, 0.9, 0.95, 0.99)))
## summary(): 最小値・四分位・平均などの要約
cat("\nCL_mean (主解析) の要約\n");          print(summary(adm$CL_mean))
cat("\nCL_mean_within (主曝露) の要約\n");    print(summary(adm$CL_mean_within))
cat("\nCL_sum (感度分析) の要約\n");          print(summary(adm$CL_sum))
cat("\nCL_mean と w_i の相関 (CL_sum は w_i に強く依存するので、使うときは w_i を共変量に)\n")
print(adm[!is.na(CL_mean), .(cor_CL_mean_w = cor(CL_mean, w_i), cor_CL_sum_w = cor(CL_sum, w_i))])

out <- adm[, .(adm_key, fac_id, pt_id, adm_date, dis_date, los_days, w_i,
               win_start, win_end, census_sum, self_days, census_sum_excl,
               fy, n_cardio, doc_status,
               CL_mean, CL_mean_fac, CL_mean_year, CL_mean_within, CL_mean_within_z,
               CL_sum,  CL_sum_fac,  CL_sum_year,  CL_sum_within,  CL_sum_within_z,
               incomplete_days, flag_incomplete)]
fwrite(out, OUTFILE)                                    # fwrite(): CSV に高速で書き出す
fwrite(cal[, .(fac_id, date, census, complete)], OUTFILE_CENSUS)
issues_dt <- rbindlist(issues, use.names = TRUE)        # rbindlist(): リスト内の表を縦につなげる
fwrite(issues_dt, OUTFILE_ISSUES)
cat(sprintf("\n保存しました: %s (%d 行) / %s (%d 行) / %s (%d 行)\n",
            OUTFILE, nrow(out), OUTFILE_CENSUS, nrow(cal), OUTFILE_ISSUES, nrow(issues_dt)))

## -----------------------------------------------------------------------------
## 解析コホートへの結合と分解のかけ直し(本番での使い方の例)
## -----------------------------------------------------------------------------
## cohort[, adm_key := paste(fac_id, pt_id, to_idate(adm_date), sep = "_")]  # 日付の書式をそろえてからキーを作る
## cohort <- out[, .(adm_key, w_i, n_cardio, doc_status, CL_mean, CL_sum, flag_incomplete)][cohort, on = "adm_key"]
## cohort[, .N, keyby = doc_status]           # 結合できなかった症例 (NA) と医師数の問題の件数を記録
## cohort <- cohort[doc_status == "ok"]       # 医師数が使えない施設・年度を除く
## decompose_wb(cohort, "CL_mean")            # 主曝露: CL_mean_within_z
## decompose_wb(cohort, "CL_sum")             # 感度分析: CL_sum_within_z (w_i を共変量に入れる版も)
## 感度分析: cohort[flag_incomplete == FALSE] で同じ解析を繰り返す
