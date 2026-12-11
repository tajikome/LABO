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
;;;
;;; 【自動ブロック化】KL・TRIモードでは、四角形と追加図形を
;;;   1つのブロックにする（基点: 四角形の左下 / ブロック名: BLK_ランダム8文字）
;;;   RCモード（四角形のみ）はブロック化しない
;;;
;;; 【画層】ブロックとその中の図形を、次の画層にする（無ければ作成）
;;;   KLモード : L-KAGU   TRIモード : L-KIKI
;;;   RCモード : 現在の画層のまま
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
  (setq name (cond ((= *rc-mode* "KL") "L-KAGU")
                   ((= *rc-mode* "TRI") "L-KIKI")))
  (cond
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
            (cons 8 (rc-layer))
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
          (cons 8 (rc-layer))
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
(defun rc-blockize (base ents / nm ss os ce nrm)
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
      (setq nrm (trans '(0.0 0.0 1.0) 1 0 T))
      (entmake
        (list '(0 . "INSERT")
              (cons 2 nm)
              (cons 8 (rc-layer))
              (cons 10 (trans base 1 nrm))
              '(41 . 1.0) '(42 . 1.0) '(43 . 1.0)
              (cons 50 (angle '(0.0 0.0 0.0) (trans '(1.0 0.0 0.0) 1 nrm T)))
              (cons 210 nrm))))))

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
(princ "\n  KL=縦線のみ / TRI=逆三角形のみ")
(princ "\n  基点指定 → 幅 → 高さ(Enterで幅と同じ) を連続作図（次は右へ500離れた位置）")
(princ "\n       幅の入力でEnter=終了 / B=基点を指定し直す / K=KL / M=TRI / R=RC")
(princ)