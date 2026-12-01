;;; AB.lsp - 選択した図形を「近接するまとまり」ごとに自動でブロック化
;;; 基点: AB = 各まとまりの左下 / ABM = 最下部の中点 / ABC = ブロック内の四角・円の図心
;;;
;;; AB  : その場でブロック化
;;; ABM : ブロック化して(基点=最下部の中点)、指定した位置へ移動(MOVE と同じ操作)
;;; ABC : ブロック化して(基点=四角・円の図心)、元はその場に残し、指定した位置へコピー配置
;;;
;;; 使い方: APPLOAD で読み込み → コマンド → 図形を窓選択
;;;   ABM / ABC は、まとまりごと(左→右の順)に、元の MOVE と同じ操作で
;;;   移動先を聞きます(基点=ブロックの基点)。Enter でスキップ、Esc で中断。
;;;
;;; 「同じブロックとみなす隙間」は下の *abk-tol* で固定(入力は不要)

(vl-load-com)

;; 同じブロックとみなす最大の隙間(図面単位)。変えたいときはここを書き換える
(setq *abk-tol* 5.0)

;; 図形のバウンディングボックス (minx miny maxx maxy) / 取得不可なら nil
(defun abk-bbox (en / obj mn mx r)
  (setq obj (vlax-ename->vla-object en))
  (setq r (vl-catch-all-apply 'vla-getboundingbox (list obj 'mn 'mx)))
  (if (vl-catch-all-error-p r)
    nil
    (progn
      (setq mn (vlax-safearray->list mn)
            mx (vlax-safearray->list mx))
      (list (car mn) (cadr mn) (car mx) (cadr mx))
    )
  )
)

;; グループ = (minx miny maxx maxy 図形リスト)
(defun abk-overlap (a b tol)
  (and (<= (- (car a) tol) (nth 2 b))
       (>= (+ (nth 2 a) tol) (car b))
       (<= (- (cadr a) tol) (nth 3 b))
       (>= (+ (nth 3 a) tol) (cadr b))
  )
)

(defun abk-merge (a b)
  (list (min (car a) (car b))
        (min (cadr a) (cadr b))
        (max (nth 2 a) (nth 2 b))
        (max (nth 3 a) (nth 3 b))
        (append (nth 4 a) (nth 4 b))
  )
)

(setq *abk-seed* nil)

;; 0 ～ n-1 の乱数を返す
(defun abk-rand (n)
  (setq *abk-seed*
    (1+ (rem (+ (* (if *abk-seed* *abk-seed* 1) 75)
                74
                (rem (getvar "MILLISECS") 65536))
             65536))
  )
  (rem *abk-seed* n)
)

;; ランダムな未使用ブロック名 (例: BLK_K7Q2ZP9A) を返す
(defun abk-newname (/ chars nm i)
  (setq chars "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")
  (setq nm "")
  (while (or (= nm "") (tblsearch "BLOCK" nm))
    (setq nm "BLK_" i 0)
    (repeat 8
      (setq nm (strcat nm (substr chars (1+ (abk-rand 36)) 1)))
    )
  )
  nm
)

;; ブロック名 nm の挿入図形を点 pt(WCS)に作成して図形名を返す
(defun abk-insert (nm pt)
  (entmake
    (list '(0 . "INSERT")
          (cons 2 nm)
          (cons 8 (getvar "CLAYER"))
          (cons 10 pt)
          '(41 . 1.0) '(42 . 1.0) '(43 . 1.0)
          '(50 . 0.0)
    )
  )
  (entlast)
)

;; ブロックの基点を返す
;;   AB  : まとまりの左下
;;   ABM : まとまりの最下部の中点
;;   ABC : まとまりの中で最も大きい図形(四角・円)の図心
(defun abk-basept (g mode / x1 y1 x2 y2 best bestbb barea e bb a ed c)
  (setq x1 (car g) y1 (cadr g) x2 (nth 2 g) y2 (nth 3 g))
  (cond
    ((= mode "ABM")
     (list (/ (+ x1 x2) 2.0) y1 0.0))
    ((= mode "ABC")
     (setq best nil bestbb nil barea 0.0)
     (foreach e (nth 4 g)
       (setq bb (abk-bbox e))
       (if bb
         (progn
           (setq a (* (- (nth 2 bb) (car bb)) (- (nth 3 bb) (cadr bb))))
           (if (> a barea) (setq barea a best e bestbb bb))
         )
       )
     )
     (cond
       ;; 円・楕円は中心そのものを図心にする
       ((and best
             (member (cdr (assoc 0 (setq ed (entget best)))) '("CIRCLE" "ELLIPSE")))
        (setq c (cdr (assoc 10 ed)))
        (list (car c) (cadr c) 0.0))
       ;; 四角などは外形の中心
       (bestbb
        (list (/ (+ (car bestbb) (nth 2 bestbb)) 2.0)
              (/ (+ (cadr bestbb) (nth 3 bestbb)) 2.0) 0.0))
       ;; 面積のある図形が無ければ、まとまり全体の中心
       (T (list (/ (+ x1 x2) 2.0) (/ (+ y1 y2) 2.0) 0.0))
     ))
    (T (list x1 y1 0.0))
  )
)

;; 共通処理  mode = "AB" / "ABM" / "ABC"
(defun abk-run (mode / ss tol i en bb g h e groups rest changed
                       os ce nm pt ss2 ins items n k it ed p r tgt cur
                       cnt placed cancelled undo-open *error*)

  (defun *error* (msg)
    (redraw)
    (if os (setvar "OSMODE" os))
    (if ce (setvar "CMDECHO" ce))
    (if undo-open (command "_.undo" "_end"))
    (if (and msg
             (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*QUIT*,*EXIT*")))
      (princ (strcat "\nエラー: " msg))
    )
    (princ)
  )

  (setq ss (ssget))
  (if ss
    (progn
      (setq tol *abk-tol*)

      ;; --- グルーピング ---
      (setq i 0 groups nil)
      (repeat (sslength ss)
        (setq en (ssname ss i)
              i  (1+ i)
              bb (abk-bbox en)
        )
        (if bb
          (progn
            (setq g (append bb (list (list en))))
            (setq changed T)
            (while changed
              (setq changed nil rest nil)
              (foreach h groups
                (if (abk-overlap g h tol)
                  (setq g (abk-merge g h) changed T)
                  (setq rest (cons h rest))
                )
              )
              (setq groups rest)
            )
            (setq groups (cons g groups))
          )
        )
      )

      ;; 左→右(同じ X なら下→上)の順に並べる
      (setq groups
        (vl-sort groups
          '(lambda (a b)
             (or (< (car a) (car b))
                 (and (equal (car a) (car b) 1e-6) (< (cadr a) (cadr b)))
             )
           )
        )
      )

      ;; --- ブロック化(その場で) ---
      (setq os (getvar "OSMODE") ce (getvar "CMDECHO"))
      (setvar "OSMODE" 0)
      (setvar "CMDECHO" 0)
      (command "_.undo" "_begin")
      (setq undo-open T cnt 0 items nil)
      (foreach g groups
        (setq nm  (abk-newname)
              pt  (abk-basept g mode)
              ss2 (ssadd)
        )
        (foreach e (nth 4 g) (ssadd e ss2))
        (command "_.-block" nm pt ss2 "")
        (setq ins (abk-insert nm pt))
        (setq items (cons (list ins pt nm) items))
        (setq cnt (1+ cnt))
      )
      (setq items (reverse items))
      (setvar "OSMODE" os)   ; 配置位置の指定ではスナップを使えるように戻す

      ;; --- ABM / ABC: 元の MOVE コマンドで基点(左下)を指定位置へ配置 ---
      ;;   ABM = ブロックを移動 / ABC = 元を残してコピーを作り、それを移動
      (setq placed 0 cancelled nil)
      (if (/= mode "AB")
        (progn
          (setq n (length items) k 0)
          (foreach it items
            (if (not cancelled)
              (progn
                (setq k (1+ k) p (cadr it))
                (setq tgt (if (= mode "ABC")
                            (abk-insert (nth 2 it) p)
                            (car it)))
                (princ (strcat "\n[" (itoa k) "/" (itoa n) "] "
                               (if (= mode "ABC") "コピー" "移動")
                               "先を指定 <Enter=スキップ>: "))
                ;; 基点は左下(スナップなし)、移動先は通常どおり指定(プレビュー付き)
                (setq r (vl-catch-all-apply 'command
                          (list "_.move" tgt "" "_non" (trans p 0 1) pause)))
                (cond
                  ((vl-catch-all-error-p r)   ; Esc で中断
                   (setq cancelled T)
                   (if (= mode "ABC") (entdel tgt))
                  )
                  (T
                   (setq cur (cdr (assoc 10 (entget tgt))))
                   ;; Enter だと「基点の座標ぶん」動くので、その場合はスキップ扱いに戻す
                   (if (equal (list (car cur) (cadr cur))
                              (list (* 2.0 (car p)) (* 2.0 (cadr p)))
                              1e-6)
                     (if (= mode "ABC")
                       (entdel tgt)
                       (progn
                         (setq ed (entget tgt))
                         (entmod (subst (cons 10 p) (assoc 10 ed) ed))
                       )
                     )
                     (setq placed (1+ placed))
                   )
                  )
                )
              )
            )
          )
        )
      )

      (command "_.undo" "_end")
      (setq undo-open nil)
      (setvar "CMDECHO" ce)
      (princ
        (cond
          ((= mode "ABM")
           (strcat "\n" (itoa cnt) " 個のブロックを作成し、" (itoa placed) " 個を移動しました。"))
          ((= mode "ABC")
           (strcat "\n" (itoa cnt) " 個のブロックを作成し、" (itoa placed) " 個をコピー配置しました。"))
          (T
           (strcat "\n" (itoa cnt) " 個のブロックを作成しました。"))
        )
      )
    )
  )
  (princ)
)

(defun c:AB  () (abk-run "AB"))
(defun c:ABM () (abk-run "ABM"))
(defun c:ABC () (abk-run "ABC"))

(princ "\nAB / ABM / ABC を読み込みました。")
(princ)