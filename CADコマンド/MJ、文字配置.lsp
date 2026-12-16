;;; 文字配置_MJ.lsp (UTF-8 BOMあり / 日本語メッセージ版)
;;; MJ : クリック位置から指定方向へ120離して文字を配置する。方向に応じて回転角を変える。
;;;      入力の途中で J を入力すると、配置方式を「オブジェクトの図心」に切り替える(もう一度 J で戻る)。
;;;      図心モード: 選択したオブジェクトの図心(外接矩形の中心)に文字を配置する。
;;;       ブロックの場合は、ブロック内部の四角(閉じた4頂点のポリライン)の図心に配置する。
;;; MJJ : 図心モードで開始する(J でクリック位置方式に切替可)。
;;; 位置指定の入力中に H を入力すると、選択した文字をその場で180度反転する。
;;; MJH : 選択した文字の180度反転だけを実行する。
;;; 配置後に文字編集(DDEDIT)が開き、その場で文字内容を入力する。
(vl-load-com)

;;; ---- 共通設定 ----
(setq *MJ-LAY*  "L-MOJI")   ; 画層
(setq *MJ-STL*  "7")        ; 文字スタイル
(setq *MJ-H*    150.0)      ; 文字の高さ
(setq *MJ-W*    0.7)        ; 幅係数
(setq *MJ-DIST* 120.0)      ; MJ: クリック位置からの距離
(setq *MJJ-ROT* 0.0)        ; 図心モード: 文字の回転角度(度)
(if (null *MJ-REV*) (setq *MJ-REV* nil))     ; MJ: nil=標準 / T=反転
(setq *MJ-HIST* nil)                         ; 配置した文字の履歴(U用。MJ実行ごとにリセット)
(setq *MJ-CEN* nil)                          ; MJ: nil=クリック位置方式(標準) / T=図心方式
(if (null *MJ-TXT*) (setq *MJ-TXT* "文字"))  ; 編集前の仮文字(前回入力値)

;;; ---- 共通関数 ----
(defun MJ:err (msg)
  (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*QUIT*")))
    (princ (strcat "\nエラー: " msg)))
  (princ))

;; 画層・文字スタイルの準備。使用する文字スタイル名を返す
(defun MJ:prepare ( / stl)
  (if (null (tblsearch "LAYER" *MJ-LAY*))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord")
                   (cons 2 *MJ-LAY*) '(70 . 0) '(62 . 7) '(6 . "Continuous"))))
  (setq stl *MJ-STL*)
  (if (null (tblsearch "STYLE" stl))
    (progn
      (princ (strcat "\n文字スタイル「" stl "」がないため現在のスタイルを使用します。"))
      (setq stl (getvar "TEXTSTYLE"))))
  stl)

;; 仮文字を配置して図形名を返す
;; wpos=WCS座標 / deg=回転角度(度, UCS基準)
(defun MJ:place (wpos deg stl / ang)
  (setq ang (+ (* deg (/ pi 180.0))
               (angle '(0 0 0) (trans '(1 0 0) 1 0 T))))
  (entmake
    (list '(0 . "TEXT")
          (cons 8 *MJ-LAY*)
          (cons 10 wpos)
          (cons 40 *MJ-H*)
          (cons 1 *MJ-TXT*)
          (cons 50 ang)
          (cons 41 *MJ-W*)
          (cons 51 0.0)
          (cons 7 stl)
          '(72 . 4)                         ; 中央(M)
          (cons 11 wpos)
          '(73 . 0)))
  (entlast))

;; 配置した文字を編集する。確定=T / 取り消し=nil(仮文字は削除)
(defun MJ:edit (ent / res ed)
  (princ "\n文字内容を入力してください(ESCで取り消し)")
  (setq res (vl-catch-all-apply
              '(lambda () (command "_.DDEDIT" ent ""))))
  (if (vl-catch-all-error-p res)
    (progn
      (if (entget ent) (entdel ent))
      (princ "\n取り消しました。")
      nil)
    (progn
      (if (setq ed (entget ent))
        (setq *MJ-TXT* (cdr (assoc 1 ed))))
      (setq *MJ-HIST* (cons ent *MJ-HIST*))
      T)))

;; 図形が削除済み(または無効)ならT
(defun MJ:erased-p (ent / r)
  (setq r (vl-catch-all-apply
            '(lambda () (vlax-erased-p (vlax-ename->vla-object ent)))))
  (or (vl-catch-all-error-p r) (and r T)))

;; 文字をそれぞれの中心を軸に180度回転する。成功=T / 失敗=nil
(defun MJ:rot180 (ent / obj cen)
  (and (not (MJ:erased-p ent))
       (setq cen (MJ:bbox-center ent))
       (setq obj (vlax-ename->vla-object ent))
       (not (vl-catch-all-error-p
              (vl-catch-all-apply
                '(lambda () (vla-Rotate obj (vlax-3d-point cen) pi)))))))

;; 選択した文字を一括反転する(H)。続行=T
(defun MJ:flip ( / ss i ent done ng)
  (princ "\n反転する文字を選択してください。")
  (if (setq ss (ssget '((0 . "TEXT,MTEXT"))))
    (progn
      (setq i 0 done nil ng 0)
      (repeat (sslength ss)
        (setq ent (ssname ss i))
        (if (MJ:rot180 ent)
          (setq done (cons ent done))
          (setq ng (1+ ng)))
        (setq i (1+ i)))
      (if done
        (setq *MJ-HIST* (cons done *MJ-HIST*)))   ; リスト=反転の履歴
      (princ (strcat "\n" (itoa (length done)) " 個の文字を反転しました。"))
      (if (> ng 0)
        (princ (strcat "\n" (itoa ng) " 個は反転できませんでした(ロック画層などを確認してください)。")))))
  T)

;; ひとつ戻る: 直前の配置(削除)または反転(元の向きに戻す)を取り消す
(defun MJ:undo ( / item)
  ;; すでに削除済み(Undo等)の配置図形は履歴から読み飛ばす
  (while (and *MJ-HIST*
              (/= (type (car *MJ-HIST*)) 'LIST)
              (MJ:erased-p (car *MJ-HIST*)))
    (setq *MJ-HIST* (cdr *MJ-HIST*)))
  (if (null *MJ-HIST*)
    (princ "\n戻せる操作がありません。")
    (progn
      (setq item (car *MJ-HIST*)
            *MJ-HIST* (cdr *MJ-HIST*))
      (if (= (type item) 'LIST)
        (progn
          (foreach ent item (MJ:rot180 ent))
          (princ "\n直前の反転を元に戻しました。"))
        (progn
          (entdel item)
          (princ "\n直前の文字を削除しました(ひとつ戻る)。")))))
  T)

;; MJ: 1回分の配置。続行=T / 終了=nil
(defun MJ:do-place (pt stl / dpt dx dy pos deg ent)
  (setq dpt (getpoint pt "\n配置方向をカーソルで指定: "))
  (if (null dpt)
    (progn (princ "\nクリック位置の指定に戻ります。") T)
    (progn
      (setq dx (- (car dpt) (car pt))
            dy (- (cadr dpt) (cadr pt)))
      (if (and (equal dx 0.0 1e-9) (equal dy 0.0 1e-9))
        (progn (princ "\n方向が定まりません。") T)
        (progn
          (if (>= (abs dx) (abs dy))
            ;; X方向
            (progn
              (setq pos (list (+ (car pt) (if (> dx 0) *MJ-DIST* (- *MJ-DIST*)))
                              (cadr pt) (caddr pt)))
              (setq deg (if (> dx 0)
                          (if *MJ-REV* 90.0 270.0)
                          (if *MJ-REV* 270.0 90.0))))
            ;; Y方向(回転は0。変更したい場合はここを書き換え)
            (progn
              (setq pos (list (car pt)
                              (+ (cadr pt) (if (> dy 0) *MJ-DIST* (- *MJ-DIST*)))
                              (caddr pt)))
              (setq deg 0.0)))
          (setq ent (MJ:place (trans pos 1 0) deg stl))
          (MJ:edit ent))))))

;;; ============================================================
;;; 図心まわりの補助関数(旧MJJ)
;;; ============================================================

;; 閉じたポリライン頂点リストの面積(符号付き)
(defun MJ:poly-area (pts / s n i p q)
  (setq s 0.0 n (length pts) i 0)
  (while (< i n)
    (setq p (nth i pts)
          q (nth (rem (1+ i) n) pts))
    (setq s (+ s (- (* (car p) (cadr q)) (* (car q) (cadr p)))))
    (setq i (1+ i)))
  (/ s 2.0))

;; ブロック内部の四角の図心(WCS)を返す
;; 四角 = 閉じた4頂点のLWPOLYLINE。複数ある場合は面積が最大のもの。なければnil
(defun MJ:block-rect-center (ent / ed bdef bp e ed2 fl pts el best besta a
                                   ins sx sy sz rot nrm cx cy x0 y0 z0 xr yr p g)
  (setq ed   (entget ent))
  (setq bdef (tblsearch "BLOCK" (cdr (assoc 2 ed))))
  (if (null bdef)
    nil
    (progn
      (setq bp (cdr (assoc 10 bdef)))       ; ブロックの基点
      (setq e  (cdr (assoc -2 bdef)))       ; ブロック内の最初の図形
      (while e
        (setq ed2 (entget e))
        (setq fl (cond ((cdr (assoc 70 ed2))) (T 0)))
        (if (and (= (cdr (assoc 0 ed2)) "LWPOLYLINE")
                 (= 1 (logand 1 fl))        ; 閉じている
                 (= 4 (cdr (assoc 90 ed2)))) ; 4頂点
          (progn
            (setq pts nil)
            (foreach g ed2
              (if (= (car g) 10) (setq pts (append pts (list (cdr g))))))
            (setq el (cond ((cdr (assoc 38 ed2))) (T 0.0)))
            (setq a (abs (MJ:poly-area pts)))
            (if (or (null best) (> a besta))
              (setq best (cons pts el) besta a))))
        (setq e (entnext e)))
      (if (null best)
        nil
        (progn
          (setq pts (car best)
                el  (cdr best))
          (setq cx (/ (apply '+ (mapcar 'car pts)) 4.0)
                cy (/ (apply '+ (mapcar 'cadr pts)) 4.0))
          ;; ブロック挿入時の尺度・回転・挿入点・法線を反映
          (setq ins (cdr (assoc 10 ed))
                sx  (cond ((cdr (assoc 41 ed))) (T 1.0))
                sy  (cond ((cdr (assoc 42 ed))) (T 1.0))
                sz  (cond ((cdr (assoc 43 ed))) (T 1.0))
                rot (cond ((cdr (assoc 50 ed))) (T 0.0))
                nrm (cond ((cdr (assoc 210 ed))) (T '(0.0 0.0 1.0))))
          (setq x0 (* (- cx (car bp)) sx)
                y0 (* (- cy (cadr bp)) sy)
                z0 (* (- el (caddr bp)) sz))
          (setq xr (- (* x0 (cos rot)) (* y0 (sin rot)))
                yr (+ (* x0 (sin rot)) (* y0 (cos rot))))
          (setq p (list (+ (car ins) xr) (+ (cadr ins) yr) (+ (caddr ins) z0)))
          (trans p nrm 0))))))

;; 外接矩形の中心(WCS)を返す。取得できなければnil
(defun MJ:bbox-center (ent / obj mn mx)
  (setq obj (vlax-ename->vla-object ent))
  (if (vl-catch-all-error-p
        (vl-catch-all-apply
          '(lambda () (vla-getboundingbox obj 'mn 'mx))))
    nil
    (progn
      (setq mn (vlax-safearray->list mn)
            mx (vlax-safearray->list mx))
      (mapcar '(lambda (a b) (/ (+ a b) 2.0)) mn mx))))

;; 配置位置(図心)を返す。ブロックは内部の四角、それ以外は外接矩形の中心
(defun MJ:center (ent / cen)
  (if (= (cdr (assoc 0 (entget ent))) "INSERT")
    (progn
      (setq cen (MJ:block-rect-center ent))
      (if (null cen)
        (progn
          (princ "\nブロック内に四角(閉じた4頂点のポリライン)がないため、ブロック全体の中心にします。")
          (setq cen (MJ:bbox-center ent)))))
    (setq cen (MJ:bbox-center ent)))
  cen)


;; 図心方式: オブジェクトの図心に1回配置。続行=T
(defun MJ:do-center (ent stl / cen tent)
  (setq cen (MJ:center ent))
  (if (null cen)
    (progn (princ "\n図心を取得できませんでした。") T)
    (progn
      (setq tent (MJ:place cen *MJJ-ROT* stl))
      (MJ:edit tent)
      T)))

;;; ============================================================
;;; MJ : クリック位置から指定方向へ120離して文字を配置
;;;      途中で J を入力 → オブジェクトの図心に配置する方式へ切替(再度 J で戻る / 次回もMJはクリック位置方式、MJJは図心方式から開始)
;;;      途中で H を入力 → 選択した文字を180度反転(U で元に戻せる)
;;;      途中で U を入力 → 直前の配置・反転を取り消してひとつ戻る(繰り返し可)
;;;      方向指定の途中でEnter → クリック位置の指定に戻る
;;; ============================================================
(defun MJ:main (cenmode / *error* stl pt sel)
  (defun *error* (msg) (MJ:err msg))
  (setq stl (MJ:prepare))
  (setq *MJ-HIST* nil)
  (setq *MJ-CEN* cenmode)              ; 開始方式(MJ=クリック位置 / MJJ=図心)
  (while
    (if *MJ-CEN*
      ;; ---- 図心方式 ----
      (progn
        (initget "J U H")
        (setq sel (entsel "\n文字を配置するオブジェクトを選択 [クリック位置方式に切替(J)/文字反転(H)/ひとつ戻る(U)] <終了>: "))
        (cond
          ((= sel "U") (MJ:undo))
          ((= sel "H") (MJ:flip))
          ((= sel "J")
           (setq *MJ-CEN* nil)
           (princ "\n→ クリック位置方式に切り替えました。")
           T)
          ((null sel) nil)                  ; Enter/ESCで終了
          (T (MJ:do-center (car sel) stl))))
      ;; ---- クリック位置方式 ----
      (progn
        (initget "R J U H")
        (setq pt (getpoint
                   (strcat "\nクリック位置を指定 [回転反転(R)/図心方式に切替(J)/文字反転(H)/ひとつ戻る(U)] <現在: "
                           (if *MJ-REV* "反転(X+=90 / X-=270)" "標準(X+=270 / X-=90)")
                           ">: ")))
        (cond
          ((= pt "U") (MJ:undo))
          ((= pt "H") (MJ:flip))
          ((= pt "J")                       ; 図心方式へ切替
           (setq *MJ-CEN* T)
           (princ "\n→ 図心方式に切り替えました。")
           T)
          ((= pt "R")                       ; 反転切替
           (setq *MJ-REV* (not *MJ-REV*))
           (princ (if *MJ-REV*
                    "\n→ 反転: X+方向=90 / X-方向=270"
                    "\n→ 標準: X+方向=270 / X-方向=90"))
           T)
          ((null pt) nil)                   ; Enter/ESCで終了
          (T (MJ:do-place pt stl))))))
  (princ))

;; MJ: クリック位置方式で開始 / MJJ: 図心方式で開始
(defun c:MJ () (MJ:main nil))
(defun c:MJJ () (MJ:main T))

;; MJH: 文字反転だけを実行する
(defun c:MJH ( / *error*)
  (defun *error* (msg) (MJ:err msg))
  (setq *MJ-HIST* nil)
  (MJ:flip)
  (princ))

(princ "\n読込完了: MJ(クリック位置から120離して配置) / MJJ(図心に配置) / MJH(文字反転) ※途中でJを入力すると方式切替")
(princ)