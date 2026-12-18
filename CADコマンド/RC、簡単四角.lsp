;;; ============================================================
;;; RC コマンド - 四角形作成（連続作図対応）
;;;   基点指定 → X幅入力 → Y高さ入力
;;;   高さ入力で Enter のみ押すと、幅と同じ値（正方形）になる
;;;   作図後は、直前の四角形の右端から右へ500離した位置を
;;;   次の基点として自動で連続作図する
;;;   終了: 幅の入力で Enter / Esc
;;;   B   : 幅の入力時に「B」で基点を指定し直す
;;;   追加図形の切替（基点指定時・幅の入力時）
;;;     K : KL   M : TRI   R : RC（四角形のみ）
;;;   起動コマンド（開始時のモードを選ぶ）
;;;     RC : 四角形のみ   RCK : KL付き   RCM : TRI付き
;;;   単体コマンド（現在の画層に作図、ブロック化なし）
;;;     KL : 中心点を指定して縦線   TRI : 下の頂点を指定して逆三角形
;;;   変更コマンド
;;;     TK : 選択したブロック（RCMで作成したもの）のTRIをKLに変更
;;;          ブロックの画層はそのまま。内部の図形は0画層にして作り直される
;;;   回転コマンド
;;;     RCH : 選択した図形を180°回転（選択全体の中心が回転の基点）
;;;
;;; 【自動ブロック化】KL・TRIモードでは、四角形と追加図形を
;;;   1つのブロックにする（基点: 四角形の左下 / ブロック名: BLK_ランダム8文字）
;;;   RCモード（四角形のみ）はブロック化しない
;;;
;;; 【画層】ブロック（挿入図形）を次の画層にする（無ければ作成）
;;;   KLモード : L-KAGU   TRIモード : L-KIKI
;;;   RCモード : 現在の画層のまま
;;;   ブロックの内部の図形は0画層（ブロックの画層に従う）
;;;
;;; 【追加図形】四角形の上辺の中点に作図
;;;   KL  : 中点を中心にした長さ100の縦線（上下に50ずつ）
;;;   TRI : 中点を下の頂点にした1辺150の逆三角形
;;;
;;; 【寸法がおかしくなる対策】
;;;   RECTANGコマンドは「オブジェクトスナップ」や、前回設定した
;;;   「面取り/フィレット/線幅」の影響を受けて寸法がずれることが
;;;   あったため、entmakeで直接ポリラインを作図する方式に変更。
;;; ============================================================

;; 数値を表示用の文字列にする（小数第2位まで、末尾の0は削除）
;;   例: 1250.0 → "1250" / 1250.5 → "1250.5"
(defun rc-fmt (v / s)
  (setq s (rtos v 2 2))
  (if (vl-string-search "." s)
    (progn
      (while (= (substr s (strlen s)) "0")
        (setq s (substr s 1 (1- (strlen s)))))
      (if (= (substr s (strlen s)) ".")
        (setq s (substr s 1 (1- (strlen s)))))))
  s
)

;; 現在のモードで使う画層名を返す（画層が無ければ作成する）
(defun rc-layer (/ name)
  (setq name (cond (*rc-force-layer* nil)
                   ((= *rc-mode* "KL") "L-KAGU")
                   ((= *rc-mode* "TRI") "L-KIKI")))
  (cond
    (*rc-force-layer* *rc-force-layer*)   ; TK : 元の画層のまま
    ((null name) (getvar "CLAYER"))
    (T
     (if (not (tblsearch "LAYER" name))
       (entmake (list '(0 . "LAYER")
                      '(100 . "AcDbSymbolTableRecord")
                      '(100 . "AcDbLayerTableRecord")
                      (cons 2 name)
                      '(70 . 0)
                      '(62 . 7)
                      '(6 . "Continuous"))))
     name)))

;; 図形(四角形・KL・TRI)の画層
;;   ブロックにする場合は0画層（ブロックの画層に従う）、しない場合は通常の画層
(defun rc-ent-layer ()
  (if (or *rc-mode* *rc-block-p*) "0" (rc-layer)))

;; 閉じた軽量ポリラインを直接作図する
;;   ucs-pts : 頂点のリスト(現在のUCS座標)
;;   成功すれば図形データ、失敗すれば nil を返す
(defun rc-make-pline (ucs-pts / nrm pts)
  ;; 現在UCSのZ軸(WCS表記) = ポリラインの押し出し方向
  (setq nrm (trans '(0.0 0.0 1.0) 1 0 T))
  ;; 頂点をUCS→OCSへ変換
  (setq pts (mapcar '(lambda (p) (trans p 1 nrm)) ucs-pts))
  (entmake
    (append
      (list '(0 . "LWPOLYLINE")
            '(100 . "AcDbEntity")
            (cons 8 (rc-ent-layer))
            '(100 . "AcDbPolyline")
            (cons 90 (length pts))
            '(70 . 1)                    ; 1 = 閉じる
            (cons 38 (caddr (car pts))))  ; 高さ(Elevation)
      (mapcar '(lambda (p) (cons 10 (list (car p) (cadr p)))) pts)
      (list (cons 210 nrm)))))

;; 四角形を作図する
;;   p1 : 基点(現在のUCS座標)  w : 幅  h : 高さ
(defun rc-make-rect (p1 w h)
  (rc-make-pline
    (list p1
          (list (+ (car p1) w) (cadr p1) (caddr p1))
          (list (+ (car p1) w) (+ (cadr p1) h) (caddr p1))
          (list (car p1) (+ (cadr p1) h) (caddr p1)))))

;; KL : pt を中心にした長さ100の縦線
(defun rc-make-kl (pt)
  (entmake
    (list '(0 . "LINE")
          (cons 8 (rc-ent-layer))
          (cons 10 (trans (list (car pt) (- (cadr pt) 50.0) (caddr pt)) 1 0))
          (cons 11 (trans (list (car pt) (+ (cadr pt) 50.0) (caddr pt)) 1 0)))))

;; TRI : pt を下の頂点にした1辺150の逆三角形
(defun rc-make-tri (pt)
  (rc-make-pline
    (list (polar pt (* pi (/ 120.0 180.0)) 150.0)   ; 左上
          (polar pt (* pi (/ 60.0 180.0)) 150.0)    ; 右上
          pt)))                                     ; 下

;; 現在のモード名
(defun rc-mode-name ()
  (cond ((= *rc-mode* "KL") "KL付き")
        ((= *rc-mode* "TRI") "TRI付き")
        (T "四角のみ")))

;; キー入力でモードを切り替える（K=KL / M=TRI / R=RC）
(defun rc-set-mode (key)
  (setq *rc-mode*
         (cond ((= key "K") "KL")
               ((= key "M") "TRI")
               (T nil)))
  (princ (strcat "\n切り替えました: " (rc-mode-name))))

;; 0 ～ n-1 の乱数を返す（AB.lsp と同じ方式）
(defun rc-rand (n)
  (setq *rc-seed*
    (1+ (rem (+ (* (if *rc-seed* *rc-seed* 1) 75)
                74
                (rem (getvar "MILLISECS") 65536))
             65536)))
  (rem *rc-seed* n))

;; 未使用のブロック名（例: BLK_K7Q2ZP9A）を返す
(defun rc-newname (/ chars nm)
  (setq chars "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")
  (setq nm "")
  (while (or (= nm "") (tblsearch "BLOCK" nm))
    (setq nm "BLK_")
    (repeat 8
      (setq nm (strcat nm (substr chars (1+ (rc-rand 36)) 1)))))
  nm)

;; 図形をブロック化して、同じ場所に挿入する
;;   base : ブロックの基点(現在のUCS座標)  ents : 図形名のリスト
;;   成功すれば挿入図形データ、失敗すれば nil を返す
(defun rc-blockize (base ents / nm ss os ce)
  (setq nm (rc-newname)
        ss (ssadd))
  (foreach e ents (ssadd e ss))
  (setq os (getvar "OSMODE")
        ce (getvar "CMDECHO"))
  (setvar "OSMODE" 0)
  (setvar "CMDECHO" 0)
  (command "_.-block" nm "_non" base ss "")
  (setvar "OSMODE" os)
  (setvar "CMDECHO" ce)
  (if (tblsearch "BLOCK" nm)
    (progn
      (entmake
        (list '(0 . "INSERT")
              (cons 2 nm)
              (cons 8 (rc-layer))
              (cons 10 (trans base 1 0))
              '(41 . 1.0) '(42 . 1.0) '(43 . 1.0)
              '(50 . 0.0))))))

;; 本体　init-mode : 開始時のモード（nil=RC / "KL" / "TRI"）
(defun rc-main (init-mode / pt1 width height gap loop ans mid ents *rc-mode*)
  (setq gap 500.0) ; 連続作図時の間隔（直前の四角形の右端からの距離）
  (setq *rc-mode* init-mode) ; 起動コマンドごとの開始モード

  ;; 基点指定（K / M / R で切り替えてから指定できる）
  (while (progn
           (initget "K M R")
           (setq pt1 (getpoint (strcat "\n【" (rc-mode-name) "】基点を指定 [KL付き(K)/TRI付き(M)/四角のみ(R)]: ")))
           (member pt1 '("K" "M" "R")))
    (rc-set-mode pt1))
  (if pt1
    (progn
      (setq pt1 (list (car pt1) (cadr pt1) 0.0))
      (setq loop T)
      (while loop
        (initget 6 "B K M R") ; ゼロ・負数禁止 / B=基点再指定 / K,M,R=切替
        (setq width
               (getreal (strcat "\n【" (rc-mode-name) "】幅(X)を入力 [KL付き(K)/TRI付き(M)/四角のみ(R)/基点指定(B)] <終了>: ")))
        (cond
          ;; Enter → 終了
          ((null width) (setq loop nil))

          ;; B → 基点を指定し直す
          ((= width "B")
           (setq ans (getpoint "\n新しい基点を指定: "))
           (if ans (setq pt1 (list (car ans) (cadr ans) 0.0))))

          ;; K / M / R → 切り替える
          ((member width '("K" "M" "R")) (rc-set-mode width))

          ;; 数値 → 作図
          (T
           (initget 6) ; ゼロ・負数禁止（Enterのみは許可）
           (setq height
                  (getreal (strcat "\n【" (rc-mode-name) "】高さ(Y)を入力 <" (rc-fmt width) ">: ")))
           (if (null height) (setq height width)) ; Enterのみ → 幅と同じ値

           (if (rc-make-rect pt1 width height)
             (progn
               ;; 上辺の中点に追加図形を作図し、まとめてブロック化
               (if *rc-mode*
                 (progn
                   (setq ents (list (entlast))) ; 四角形
                   (setq mid (list (+ (car pt1) (/ width 2.0)) (+ (cadr pt1) height) (caddr pt1)))
                   (if (if (= *rc-mode* "KL") (rc-make-kl mid) (rc-make-tri mid))
                     (setq ents (cons (entlast) ents)))
                   (if (not (rc-blockize pt1 ents))
                     (princ "\nブロック化に失敗しました"))))
               (princ (strcat "\n作成完了: 幅=" (rc-fmt width)
                              "mm  高さ=" (rc-fmt height) "mm  (" (rc-mode-name) ")"))
               ;; 次の基点 = 今回の右端 + gap（Yは同じ）
               (setq pt1 (list (+ (car pt1) width gap) (cadr pt1) 0.0)))
             (princ "\n作図に失敗しました（画層の状態などを確認してください）"))
          )
        )
      )
    )
  )
  (princ)
)

(defun C:RC  () (rc-main nil))    ; 標準（四角形のみ）
(defun C:RCK () (rc-main "KL"))   ; KL付きで開始
(defun C:RCM () (rc-main "TRI"))  ; TRI付きで開始

;; ---------------------------------------------------------------
;; TK : ブロック内のTRIをKLに変更
;; ---------------------------------------------------------------

;; DXFデータから値を取る（無ければ既定値）
(defun rc-dxf (d code def)
  (if (assoc code d) (cdr (assoc code d)) def))

;; 閉じた3頂点の軽量ポリライン(TRI)か
(defun rc-tri-p (d)
  (and (= (rc-dxf d 0 "") "LWPOLYLINE")
       (= (rc-dxf d 90 0) 3)
       (= 1 (logand 1 (rc-dxf d 70 0)))))

;; ブロック定義の中にTRIがあるか
(defun rc-has-tri (blkname / e found)
  (setq e (tblobjname "BLOCK" blkname))
  (while (and e (not found) (setq e (entnext e)))
    (if (rc-tri-p (entget e)) (setq found T)))
  found)

;; 軽量ポリラインの頂点をUCS座標のリストで返す
(defun rc-pline-pts (d / nrm elev pts)
  (setq nrm  (rc-dxf d 210 '(0.0 0.0 1.0))
        elev (rc-dxf d 38 0.0))
  (foreach x d
    (if (= (car x) 10)
      (setq pts (cons (trans (list (cadr x) (caddr x) elev) nrm 1) pts))))
  (reverse pts))

;; ブロック1個のTRIをKLにして作り直す　成功すればT
(defun rc-tri-to-kl (ent d / nrm base last e ents keep dd pts bottom ce *rc-force-layer* *rc-block-p*)
  (setq *rc-block-p* T) ; 内部の図形は0画層
  (setq nrm  (rc-dxf d 210 '(0.0 0.0 1.0))
        base (trans (cdr (assoc 10 d)) nrm 1)   ; 元の基点(UCS座標)
        last (entlast))
  ;; 分解
  (setq ce (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (command "_.explode" ent)
  (setvar "CMDECHO" ce)
  (setq e (entnext last))
  (while e
    (setq ents (cons e ents)
          e (entnext e)))
  ;; TRIを消してKLの位置（TRIの下の頂点）を求める
  (foreach x ents
    (setq dd (entget x))
    (if (and (null bottom) (rc-tri-p dd))
      (progn
        (setq pts (rc-pline-pts dd)
              bottom (car pts))
        (foreach p pts (if (< (cadr p) (cadr bottom)) (setq bottom p)))
        (entdel x))
      (setq keep (cons x keep))))
  ;; KLを作図（0画層）
  (if bottom
    (if (rc-make-kl bottom)
      (setq keep (cons (entlast) keep))))
  ;; 残った図形も0画層にそろえる
  (foreach x keep
    (setq dd (entget x))
    (entmod (subst (cons 8 "0") (assoc 8 dd) dd)))
  ;; 新しいブロックとして作り直す（挿入の画層は元のまま）
  (setq *rc-force-layer* (cdr (assoc 8 d)))
  (rc-blockize base keep))

(defun C:TK (/ ss i ent d ok skip *rc-mode*)
  (princ "\nTRIを含むブロックを選択: ")
  (if (setq ss (ssget '((0 . "INSERT"))))
    (progn
      (setq i 0 ok 0 skip 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              d   (entget ent)
              i   (1+ i))
        (if (and (rc-has-tri (cdr (assoc 2 d)))
                 ;; 回転・拡大縮小されていないブロックのみ
                 (equal (rc-dxf d 50 0.0) 0.0 1e-8)
                 (equal (rc-dxf d 41 1.0) 1.0 1e-8)
                 (equal (rc-dxf d 42 1.0) 1.0 1e-8)
                 (equal (rc-dxf d 43 1.0) 1.0 1e-8)
                 (rc-tri-to-kl ent d))
          (setq ok (1+ ok))
          (setq skip (1+ skip))))
      (princ (strcat "\nKLに変更: " (itoa ok) "個"
                     (if (> skip 0)
                       (strcat " / 対象外: " (itoa skip) "個（TRIなし・回転/拡大縮小あり）")
                       "")))))
  (princ))

;; ---------------------------------------------------------------
;; RCH : 選択した図形を180°回転（選択全体の中心が基点）
;; ---------------------------------------------------------------

;; 選択セット全体の中心(WCS)を返す。求められない場合は nil
(defun rc-ss-center (ss / i res minpt maxpt lo hi xmin ymin xmax ymax)
  (setq i 0)
  (repeat (sslength ss)
    (setq res (vl-catch-all-apply
                'vla-GetBoundingBox
                (list (vlax-ename->vla-object (ssname ss i)) 'minpt 'maxpt))
          i (1+ i))
    (if (not (vl-catch-all-error-p res))
      (progn
        (setq lo (vlax-safearray->list minpt)
              hi (vlax-safearray->list maxpt)
              xmin (if xmin (min xmin (car lo)) (car lo))
              ymin (if ymin (min ymin (cadr lo)) (cadr lo))
              xmax (if xmax (max xmax (car hi)) (car hi))
              ymax (if ymax (max ymax (cadr hi)) (cadr hi))))))
  (if xmin
    (list (/ (+ xmin xmax) 2.0) (/ (+ ymin ymax) 2.0) 0.0)))

(defun C:RCH (/ ss cen ce)
  (vl-load-com)
  ;; 先に選択してあればそれを使い、なければ選択する（ロック画層は除く）
  (if (not (setq ss (ssget "_I")))
    (progn
      (princ "\n180°回転する図形を選択: ")
      (setq ss (ssget "_:L"))))
  (if ss
    (if (setq cen (rc-ss-center ss))
      (progn
        (setq ce (getvar "CMDECHO"))
        (setvar "CMDECHO" 0)
        (command "_.rotate" ss "" "_non" (trans cen 0 1) 180)
        (setvar "CMDECHO" ce)
        (princ (strcat "\n" (itoa (sslength ss)) "個の図形を180°回転しました")))
      (princ "\n回転の中心を求められませんでした")))
  (princ))

;; KL 単体 : 指定点を中心に縦線（*rc-mode* をローカルにして現在の画層を使う）
(defun C:KL (/ pt *rc-mode*)
  (if (setq pt (getpoint "\n中心となる点を選択: "))
    (rc-make-kl pt))
  (princ))

;; TRI 単体 : 指定点を下の頂点にした逆三角形
(defun C:TRI (/ pt *rc-mode*)
  (if (setq pt (getpoint "\n三角形の一番下の頂点を指定: "))
    (rc-make-tri pt))
  (princ))

(princ "\n[RC] ロード完了")
(princ "\n  RC=四角形のみ / RCK=KL付き / RCM=TRI付き（KL・TRI付きは自動ブロック化）")
(princ "\n  KL=縦線のみ / TRI=逆三角形のみ / TK=ブロックのTRIをKLに変更 / RCH=180°回転")
(princ "\n  基点指定 → 幅 → 高さ(Enterで幅と同じ) を連続作図（次は右へ500離れた位置）")
(princ "\n       幅の入力でEnter=終了 / B=基点を指定し直す / K=KL / M=TRI / R=RC")
(princ)