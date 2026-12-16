;;; 連続移動 MM（前回値記憶・ひとつ戻る・軽量プレビュー付き）
;;; ・オブジェクトを選択 → 基点を1回指定
;;; ・クリック : その位置に移動確定。確定した位置が次の基点になる
;;; ・数字+Enter : 基点→カーソル方向へ、その距離だけ移動
;;; ・Enter/スペース/右クリック : 前回の距離を、いまのカーソル方向へ移動
;;; ・U または Ctrl+Z : 1回戻る（前回値も1つ前に戻る）
;;; ・Esc : 終了
;;;
;;; プレビュー: 実際のオブジェクトは動かさず、線・円・円弧・ポリラインは形、
;;;             ブロックや文字などは外形の枠を grvecs で仮表示する（軽い）。
;;;   白     = カーソル位置に移動した場合
;;;   水色線 = 基点からカーソルまで
;;; 数字入力中は、入力した数字をカーソルの近くに表示（色は *MM_TXTCOL*、既定2=黄）。
;;; ステータスバーに「距離・角度・Enterで動く距離」を表示。
;;; ロック画層のオブジェクトは選択時に除外。
;;; 選択が多くて線分が *MM_PREVIEW_MAX*(既定3000)を超えると、全体の枠だけに簡略化。
;;;
;;; 前回の距離は *MM_LastDist* に保持（再実行しても残る）
;;; *MM_NOSNAP* = T : 自前オブジェクトスナップを無効化
;;; *MM_DEBUG*  = T : キー信号を表示

(vl-load-com)

;; ---------- スナップ ----------
(defun mm:snap (pt / om s)
  (setq om (getvar "OSMODE"))
  (if (and (not *MM_NOSNAP*) (> om 0) (zerop (logand om 16384)))
    (progn
      (setq s "")
      (foreach m '((1 . "end") (2 . "mid") (4 . "cen") (8 . "nod") (16 . "qua")
                   (32 . "int") (64 . "ins") (128 . "per") (256 . "tan") (512 . "nea"))
        (if (/= 0 (logand om (car m)))
          (setq s (strcat s (if (= s "") "" ",") (cdr m)))))
      (if (/= s "")
        (cond ((osnap pt s)) (T pt))
        pt))
    pt))

;; ---------- 向き・移動ベクトル ----------
(defun mm:dir (base cur / dx dy)
  (setq dx (- (car cur) (car base))
        dy (- (cadr cur) (cadr base)))
  (if (= 1 (getvar "ORTHOMODE"))
    (if (> (abs dx) (abs dy)) (setq dy 0.0) (setq dx 0.0)))
  (list dx dy))

;; typed=数字入力文字列 / dist=距離指定(nilならカーソル位置そのまま)
(defun mm:tv (base cur typed dist / dir len d)
  (setq dir (mm:dir base cur))
  (setq len (sqrt (+ (* (car dir) (car dir)) (* (cadr dir) (cadr dir)))))
  (cond
    ((> (strlen typed) 0)
     (if (< len 1e-8) nil
       (progn (setq d (atof typed))
              (list (* (/ (car dir) len) d) (* (/ (cadr dir) len) d) 0.0))))
    (dist
     (if (< len 1e-8) nil
       (list (* (/ (car dir) len) dist) (* (/ (cadr dir) len) dist) 0.0)))
    (T
     (list (car dir) (cadr dir)
           (if (= 1 (getvar "ORTHOMODE")) 0.0
             (- (if (caddr cur) (caddr cur) 0.0) (if (caddr base) (caddr base) 0.0)))))))

(defun mm:move (ss from to)
  (command "._MOVE" ss "" "_non" from "_non" to))

(defun mm:cancel ()
  (while (> (getvar "CMDACTIVE") 0) (command)))

;; ---------- ロック画層の除外（除外した個数を返す） ----------
(defun mm:unlock (ss / i e ed lt n)
  (setq n 0 i (sslength ss))
  (while (> i 0)
    (setq i (1- i)
          e  (ssname ss i)
          ed (entget e)
          lt (tblsearch "LAYER" (cdr (assoc 8 ed))))
    (if (and lt (= 4 (logand 4 (cdr (assoc 70 lt)))))
      (progn (ssdel e ss) (setq n (1+ n)))))
  n)

;; ---------- プレビュー用の線分データ作成 ----------
;; 点のリストから (p1 p2)(p2 p3)... の平坦な線分リストを作る
(defun mm:pairs (tp closed / l pts)
  (setq l tp pts nil)
  (while (cdr l)
    (setq pts (cons (cadr l) (cons (car l) pts)))
    (setq l (cdr l)))
  (setq pts (reverse pts))
  (if (and closed (> (length tp) 2))
    (setq pts (append pts (list (last tp) (car tp)))))
  pts)

;; 四隅(UCS)から枠の線分を作る
(defun mm:rect4 (c1 c2 c3 c4)
  (list c1 c2 c2 c3 c3 c4 c4 c1))

;; WCSの対角点 lo,hi から枠(UCS)を作る
(defun mm:rect (lo hi)
  (mm:rect4 (trans (list (car lo) (cadr lo) (caddr lo)) 0 1)
            (trans (list (car hi) (cadr lo) (caddr lo)) 0 1)
            (trans (list (car hi) (cadr hi) (caddr lo)) 0 1)
            (trans (list (car lo) (cadr hi) (caddr lo)) 0 1)))

;; 全点(UCS)を囲む枠
(defun mm:minmax-rect (pts / lx ly hx hy z)
  (setq lx 1e99 ly 1e99 hx -1e99 hy -1e99 z (caddr (car pts)))
  (foreach p pts
    (if (< (car p) lx) (setq lx (car p)))
    (if (> (car p) hx) (setq hx (car p)))
    (if (< (cadr p) ly) (setq ly (cadr p)))
    (if (> (cadr p) hy) (setq hy (cadr p))))
  (mm:rect4 (list lx ly z) (list hx ly z) (list hx hy z) (list lx hy z)))

;; 外形の枠（ブロック・文字・ハッチ等）
(defun mm:bbox-pts (e / obj mn mx r)
  (setq obj (vlax-ename->vla-object e))
  (setq r (vl-catch-all-apply 'vla-getboundingbox (list obj 'mn 'mx)))
  (if (not (vl-catch-all-error-p r))
    (mm:rect (vlax-safearray->list (vlax-variant-value mn))
             (vlax-safearray->list (vlax-variant-value mx)))))

;; 1つのオブジェクトの線分リスト(UCS)
(defun mm:ent-pts (e / ed typ n z vs tp c r a1 a2 span k stp ring cl)
  (setq ed  (entget e)
        typ (cdr (assoc 0 ed))
        n   (cdr (assoc 210 ed)))
  (if (and n (not (equal n '(0.0 0.0 1.0) 1e-6))) (setq typ "OTHER"))
  (cond
    ((= typ "LINE")
     (list (trans (cdr (assoc 10 ed)) 0 1) (trans (cdr (assoc 11 ed)) 0 1)))
    ((= typ "LWPOLYLINE")
     (setq z (if (assoc 38 ed) (cdr (assoc 38 ed)) 0.0))
     (setq vs nil)
     (foreach d ed (if (= (car d) 10) (setq vs (cons (cdr d) vs))))
     (setq tp (mapcar (function (lambda (v) (trans (list (car v) (cadr v) z) 0 1)))
                      (reverse vs)))
     (setq cl (= 1 (logand 1 (cdr (assoc 70 ed)))))
     (mm:pairs tp cl))
    ((= typ "CIRCLE")
     (setq c (cdr (assoc 10 ed)) r (cdr (assoc 40 ed)) ring nil k 0)
     (repeat 32
       (setq ring (cons (trans (list (+ (car c) (* r (cos (* k (/ pi 16.0)))))
                                     (+ (cadr c) (* r (sin (* k (/ pi 16.0)))))
                                     (caddr c)) 0 1) ring))
       (setq k (1+ k)))
     (mm:pairs (reverse ring) T))
    ((= typ "ARC")
     (setq c  (cdr (assoc 10 ed)) r (cdr (assoc 40 ed))
           a1 (cdr (assoc 50 ed)) a2 (cdr (assoc 51 ed)))
     (if (<= a2 a1) (setq a2 (+ a2 (* 2 pi))))
     (setq span (- a2 a1))
     (setq stp (max 6 (fix (/ span 0.2618))))
     (setq ring nil k 0)
     (repeat (1+ stp)
       (setq ring (cons (trans (list (+ (car c) (* r (cos (+ a1 (* span (/ k (float stp)))))))
                                     (+ (cadr c) (* r (sin (+ a1 (* span (/ k (float stp)))))))
                                     (caddr c)) 0 1) ring))
       (setq k (1+ k)))
     (mm:pairs (reverse ring) nil))
    (T (mm:bbox-pts e))))

;; 選択全体の線分リスト。多すぎれば全体の枠だけに簡略化
(defun mm:collect (ss / i chunks p pts)
  (setq *MM_SIMPLE* nil chunks nil i 0)
  (repeat (sslength ss)
    (setq p (mm:ent-pts (ssname ss i)))
    (if p (setq chunks (cons p chunks)))
    (setq i (1+ i)))
  (setq pts (apply 'append chunks))
  (if (and pts (> (length pts) (* 2 (if *MM_PREVIEW_MAX* *MM_PREVIEW_MAX* 3000))))
    (progn (setq *MM_SIMPLE* T)
           (setq pts (mm:minmax-rect pts))))
  pts)

;; grvecs用：線分リストをベクトルvだけずらして色を付ける
(defun mm:vec (pts v color)
  (cons color
        (mapcar (function (lambda (p)
                  (list (+ (car p) (car v)) (+ (cadr p) (cadr v)) (+ (caddr p) (caddr v)))))
                pts)))

;; 角度(度, 0-360)の文字列
(defun mm:ang (tv / a)
  (setq a (* (/ 180.0 pi) (atan (cadr tv) (car tv))))
  (if (< a 0) (setq a (+ a 360.0)))
  (rtos a 2 1))

;; 文字送り幅（u単位）
(defun mm:adv (ch)
  (cond ((= ch ".") 0.9) ((= ch " ") 1.2) (T 1.7)))

;; 数字・記号を線で描く（7セグメント風）。左下(x,y)・高さhのgrvecs用リストを返す
;; 使える文字: 0-9 . - < ^(度) 空白
(defun mm:txtvec (str x y z h col / u i k ch segs sg se res)
  (setq u (/ h 2.0) res nil i 1)
  (repeat (strlen str)
    (setq ch   (substr str i 1)
          segs (cdr (assoc ch '(("0" . "abcdef") ("1" . "bc") ("2" . "abged")
                                ("3" . "abgcd") ("4" . "fgbc") ("5" . "afgcd")
                                ("6" . "afgedc") ("7" . "abc") ("8" . "abcdefg")
                                ("9" . "abcdfg") ("-" . "g") ("." . "p")
                                ("<" . "lm") ("^" . "nqor") (" " . "")))))
    (if segs
      (progn
        (setq k 1)
        (repeat (strlen segs)
          (setq sg (substr segs k 1))
          (setq se (cdr (assoc sg '(("a" 0 2 1 2) ("b" 1 2 1 1) ("c" 1 1 1 0)
                                    ("d" 0 0 1 0) ("e" 0 0 0 1) ("f" 0 1 0 2)
                                    ("g" 0 1 1 1) ("p" 0.5 0 0.5 0.3)
                                    ("l" 1 1.8 0 1) ("m" 0 1 1 0.2)
                                    ("n" 0.1 2 0.7 2) ("q" 0.7 2 0.7 1.4)
                                    ("o" 0.7 1.4 0.1 1.4) ("r" 0.1 1.4 0.1 2)))))
          (setq res (cons (list (+ x (* u (nth 2 se))) (+ y (* u (nth 3 se))) z)
                          (cons (list (+ x (* u (car se))) (+ y (* u (cadr se))) z) res)))
          (setq k (1+ k)))))
    (setq x (+ x (* u (mm:adv ch))))
    (setq i (1+ i)))
  (cons col (reverse res)))

;; ---------- 本体 ----------
(defun c:MM ( / ss pt1 pt_list dist_list g code val cur typed act base
                d tv to e h oldecho pts off lastms now rm vecs *error*)
  (defun *error* (msg)
    (mm:cancel)
    (redraw)
    (grtext -1 "")
    (if oldecho (setvar "CMDECHO" oldecho))
    (princ))

  (prompt "\n連続移動（クリック=移動 / 数字+Enter=距離 / Enter=前回値 / U=戻る / Esc=終了）")
  (if (and (setq ss (ssget))
           (progn
             (setq rm (mm:unlock ss))
             (if (> rm 0)
               (prompt (strcat "\nロック画層のオブジェクト " (itoa rm) " 個を除外しました。")))
             (if (> (sslength ss) 0)
               T
               (progn (prompt "\n移動できるオブジェクトがありません。") nil)))
           (setq pt1 (getpoint "\n基点を指定: ")))
    (progn
      (setq pts (mm:collect ss))
      (if *MM_SIMPLE*
        (prompt "\n選択が多いため、プレビューは全体の枠のみで表示します。"))
      (setq oldecho (getvar "CMDECHO"))
      (setvar "CMDECHO" 0)
      (setq pt_list   (list pt1)
            dist_list (list *MM_LastDist*)
            cur       pt1
            typed     ""
            lastms    0
            act       nil)
      (prompt (strcat "\n目的点を指定 または 距離を入力"
                      (if *MM_LastDist* (strcat " <前回 " (rtos *MM_LastDist*) ">") "")
                      " [Enter=前回値 / U=戻る / Esc=終了]"))

      (while (not (eq act 'END))
        (setq g    (grread T 4 0)
              code (car g)
              val  (cadr g)
              act  nil
              base (car pt_list)
              off  (mapcar '- base pt1))      ; 確定済みの移動量（プレビューの位置合わせ用）
        (if *MM_DEBUG* (prompt (strcat "\n[grread] " (vl-prin1-to-string g))))

        (cond
          ;; カーソル移動（スナップは40msに1回だけ：軽くするため）
          ((= code 5)
           (setq now (vl-catch-all-apply 'getvar '("MILLISECS")))
           (if (and (numberp now) (< (- now lastms) 40))
             (setq cur val)
             (progn (setq cur (mm:snap val))
                    (if (numberp now) (setq lastms now))))
           (setq act 'PREV))
          ;; 左クリック
          ((= code 3)
           (setq cur (mm:snap val))
           (setq act 'CLICK))
          ;; 右クリック：Enterと同じ
          ((member code '(12 25))
           (setq act 'GO))
          ;; Ctrl+Z
          ((= code 11)
           (if (= val -1) (setq act 'UNDO)))
          ;; キー入力
          ((= code 2)
           (cond
             ((or (<= 48 val 57) (= val 46) (= val 45))
              (setq typed (strcat typed (chr val)))
              (setq act 'PREV))
             ((= val 8)
              (if (> (strlen typed) 0)
                (setq typed (substr typed 1 (1- (strlen typed)))))
              (setq act 'PREV))
             ((or (= val 13) (= val 32)) (setq act 'GO))
             ((or (= val 117) (= val 85)) (setq act 'UNDO))
             ((= val 27) (setq act 'END))))
        )

        (cond
          ;; --- プレビュー表示（カーソル位置に移動した場合） ---
          ((eq act 'PREV)
           (setq tv (mm:tv base cur "" nil))
           (if tv
             (progn
               (redraw)
               (setq d (distance '(0.0 0.0 0.0) tv))
               (setq vecs (append (list 4 base (mapcar '+ base tv))
                                  (mm:vec pts (mapcar '+ off tv) 7)))
               ;; 数字入力中だけ、入力した数字を移動先の右上に表示
               (if (> (strlen typed) 0)
                 (progn
                   (setq e (mapcar '+ base tv)
                         h (* (getvar "VIEWSIZE") 0.03))
                   (setq vecs (append vecs
                                      (mm:txtvec typed (+ (car e) (* 0.8 h)) (+ (cadr e) (* 0.8 h))
                                                 (if (caddr e) (caddr e) 0.0) h
                                                 (if *MM_TXTCOL* *MM_TXTCOL* 2))))))
               (if (> (strlen typed) 0)
                 (grtext -1 (strcat "距離入力: " typed "   角度 " (mm:ang tv)))
                 (grtext -1 (strcat "距離 " (rtos d) "   角度 " (mm:ang tv)
                                    (if *MM_LastDist*
                                      (strcat "   Enter→" (rtos *MM_LastDist*))
                                      ""))))
               (if pts (grvecs vecs)))))

          ;; --- クリックで確定 ---
          ((eq act 'CLICK)
           (setq tv (mm:tv base cur "" nil))
           (setq d (if tv (distance '(0.0 0.0 0.0) tv) 0.0))
           (if (> d 1e-8)
             (progn
               (setq to (mapcar '+ base tv))
               (mm:move ss base to)
               (setq *MM_LastDist* d)
               (setq dist_list (cons d dist_list))
               (setq pt_list (cons to pt_list))
               (setq cur to typed "")
               (redraw)
               (prompt (strcat "\n入力値: " (rtos d))))
             (prompt "\n移動量が0です。")))

          ;; --- Enter：数字入力値 または 前回値を、カーソル方向へ ---
          ((eq act 'GO)
           (setq d (if (> (strlen typed) 0) (abs (atof typed)) *MM_LastDist*))
           (cond
             ((or (null d) (< d 1e-8))
              (prompt "\n前回値がありません。クリックか数字で指定してください。"))
             (T
              (setq tv (mm:tv base cur "" d))
              (if (null tv)
                (prompt "\nカーソルを動かして向きを指定してください。")
                (progn
                  (if (and (> (strlen typed) 0) (< (atof typed) 0))
                    (setq tv (mapcar '- tv)))
                  (setq to (mapcar '+ base tv))
                  (mm:move ss base to)
                  (setq *MM_LastDist* d)
                  (setq dist_list (cons d dist_list))
                  (setq pt_list (cons to pt_list))
                  (setq cur to typed "")
                  (redraw)
                  (prompt (strcat "\n移動距離: " (rtos d))))))))

          ;; --- 戻る ---
          ((eq act 'UNDO)
           (setq typed "")
           (if (> (length pt_list) 1)
             (progn
               (mm:move ss (car pt_list) (cadr pt_list))
               (setq pt_list   (cdr pt_list))
               (setq dist_list (cdr dist_list))
               (setq *MM_LastDist* (car dist_list))
               (setq cur (car pt_list))
               (redraw)
               (prompt "\n一つ前の位置に戻りました。"))
             (progn (redraw) (prompt "\nこれ以上は戻れません。"))))
        )
      )

      (redraw)
      (grtext -1 "")
      (setvar "CMDECHO" oldecho)
    )
  )
  (princ)
)
(princ "\nMM（連続移動・前回値・戻る・軽量プレビュー）読み込み完了")
(princ)