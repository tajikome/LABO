;;; ============================================================
;;; SLO  ―  オブジェクトタイプ一括選択（SLA のタイプ版）
;;;   1. 基準にするオブジェクトを選択（事前選択があればそのまま使用）
;;;   2. 窓選択 … 選んだタイプのオブジェクトだけを選択
;;;   3. 窓選択で何も選択されなければ … 図面全体（モデル + 全レイアウト）から選択
;;;
;;; 窓選択中は選んだタイプ以外のオブジェクトは無視されます
;;; ============================================================
(vl-load-com)

;; --- 重複排除（順序維持） ---
(defun _slo:uniq (lst / r)
  (foreach x lst (if (not (member x r)) (setq r (cons x r))))
  (reverse r)
)

;; --- 雲マーク判定 ---
;;   雲マーク情報(XData)がある、または全区間が同じ向きの円弧のポリライン
(defun _slo:cloud-p (e d / pts bls n i b cnt pos neg flat)
  (if (assoc -3 (entget e '("RevcloudProps")))
    T
    (progn
      (foreach x d
        (cond ((= (car x) 10) (setq pts (cons (cdr x) pts)))
              ((= (car x) 42) (setq bls (cons (cdr x) bls)))))
      (setq pts (reverse pts) bls (reverse bls)
            n (length pts) i 0 cnt 0)
      (repeat (if (= 1 (logand 1 (cdr (assoc 70 d)))) n (1- n))
        (if (> (distance (nth i pts) (nth (rem (1+ i) n) pts)) 1e-6)
          (progn
            (setq b (nth i bls) cnt (1+ cnt))
            (cond ((> b 0.05) (setq pos T))
                  ((< b -0.05) (setq neg T))
                  (T (setq flat T)))))
        (setq i (1+ i)))
      (and (>= n 4) (>= cnt 3) (not flat) (not (and pos neg)))
    )
  )
)

;; --- 図形のタイプ名（雲マークは REVCLOUD 扱い） ---
(defun _slo:type (e / d typ)
  (setq d (entget e) typ (cdr (assoc 0 d)))
  (if (and (= typ "LWPOLYLINE") (_slo:cloud-p e d)) "REVCLOUD" typ)
)

;; --- 指定タイプ以外を選択セットから除く（該当なしは nil） ---
(defun _slo:pick (ss types / i e out)
  (if ss
    (progn
      (setq out (ssadd) i 0)
      (repeat (sslength ss)
        (setq e (ssname ss i))
        (if (member (_slo:type e) types) (ssadd e out))
        (setq i (1+ i)))
      (if (> (sslength out) 0) out)
    )
  )
)

;; --- 選択セットからタイプ名リストを取得 ---
(defun _slo:types-from-ss (ss / i acc)
  (setq i 0)
  (repeat (sslength ss)
    (setq acc (cons (_slo:type (ssname ss i)) acc))
    (setq i (1+ i))
  )
  (_slo:uniq (reverse acc))
)

;; --- タイプ名 → ssget用フィルタ（複数はカンマ区切りでOR） ---
(defun _slo:type-filter (types)
  (list (cons 0 (_slo:join ","
    (_slo:uniq (mapcar '(lambda (x) (if (= x "REVCLOUD") "LWPOLYLINE" x)) types)))))
)

;; --- 区切り結合 ---
(defun _slo:join (sep lst / r)
  (if lst
    (progn
      (setq r (car lst))
      (foreach x (cdr lst) (setq r (strcat r sep x)))
      r)
    "")
)

;; --- 表示用の日本語名 ---
(defun _slo:label (typ / a)
  (setq a (assoc typ
    '(("REVCLOUD" . "雲マーク") ("LINE" . "線分") ("LWPOLYLINE" . "ポリライン") ("POLYLINE" . "旧形式/3Dポリライン")
      ("CIRCLE" . "円") ("ARC" . "円弧") ("ELLIPSE" . "楕円") ("SPLINE" . "スプライン")
      ("TEXT" . "文字") ("MTEXT" . "マルチテキスト") ("INSERT" . "ブロック")
      ("DIMENSION" . "寸法") ("LEADER" . "引出線") ("MULTILEADER" . "マルチ引出線")
      ("HATCH" . "ハッチング") ("POINT" . "点") ("SOLID" . "2D塗り潰し")
      ("ATTDEF" . "属性定義") ("VIEWPORT" . "ビューポート") ("IMAGE" . "イメージ"))))
  (if a (cdr a) typ)
)

;; --- メイン ---
(defun c:SLO (/ ss types names flt res mode)
  ;; 1. 基準オブジェクト（事前選択があればそれを使用）
  (if (not (setq ss (ssget "_I")))
    (progn
      (princ "\n基準にするオブジェクトを選択 <Enterで確定>: ")
      (setq ss (ssget))
    )
  )
  (cond
    ((null ss) (princ "\nキャンセルしました。"))
    (t
      (setq types (_slo:types-from-ss ss))
      (setq names (_slo:join ", " (mapcar '_slo:label types)))
      (setq flt (_slo:type-filter types))
      (sssetfirst nil nil) ; 事前選択を解除してから窓選択へ

      ;; 2. 窓選択（選んだタイプのみ有効）
      (princ (strcat "\nタイプ [" names "] を窓選択 <Enterで図面全体>: "))
      (setq res (_slo:pick (ssget flt) types))
      (setq mode "窓選択")

      ;; 3. 何も選択されなければ図面全体
      (if (null res)
        (progn
          (setq res (_slo:pick (ssget "_X" flt) types))
          (setq mode "図面全体")
        )
      )

      (if res
        (progn
          (sssetfirst nil res)
          (princ (strcat "\n● タイプ: " names
                         "\n● 件数: " (itoa (sslength res))
                         "  /  範囲: " mode))
        )
        (princ "\n該当オブジェクトはありませんでした。")
      )
    )
  )
  (princ)
)

(princ "\n[SLO] 読込完了 → SLO:選択タイプを窓選択（なければ図面全体）")
(princ)