;;; ============================================================
;;; RC コマンド - 四角形作成（連続作図対応）
;;;   基点指定 → X幅入力 → Y高さ入力
;;;   高さ入力で Enter のみ押すと、幅と同じ値（正方形）になる
;;;   作図後は、直前の四角形の右端から右へ500離した位置を
;;;   次の基点として自動で連続作図する
;;;   終了: 幅の入力で Enter / Esc
;;;   B   : 幅の入力時に「B」で基点を指定し直す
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

;; 四角形(閉じた軽量ポリライン)を直接作図する
;;   p1 : 基点(現在のUCS座標)  w : 幅  h : 高さ
;;   成功すれば図形データ、失敗すれば nil を返す
(defun rc-make-rect (p1 w h / nrm pts)
  ;; 現在UCSのZ軸(WCS表記) = ポリラインの押し出し方向
  (setq nrm (trans '(0.0 0.0 1.0) 1 0 T))
  ;; 4頂点をUCS→OCSへ変換
  (setq pts
         (mapcar '(lambda (p) (trans p 1 nrm))
                 (list p1
                       (list (+ (car p1) w) (cadr p1) (caddr p1))
                       (list (+ (car p1) w) (+ (cadr p1) h) (caddr p1))
                       (list (car p1) (+ (cadr p1) h) (caddr p1)))))
  (entmake
    (append
      (list '(0 . "LWPOLYLINE")
            '(100 . "AcDbEntity")
            (cons 8 (getvar "CLAYER"))
            '(100 . "AcDbPolyline")
            '(90 . 4)
            '(70 . 1)                    ; 1 = 閉じる
            (cons 38 (caddr (car pts))))  ; 高さ(Elevation)
      (mapcar '(lambda (p) (cons 10 (list (car p) (cadr p)))) pts)
      (list (cons 210 nrm)))))

(defun C:RC (/ pt1 pt2 width height gap loop ans)
  (setq gap 500.0) ; 連続作図時の間隔（直前の四角形の右端からの距離）

  (setq pt1 (getpoint "\n基点を指定: "))
  (if pt1
    (progn
      (setq pt1 (list (car pt1) (cadr pt1) 0.0))
      (setq loop T)
      (while loop
        (initget 6 "B") ; ゼロ・負数禁止 / B=基点再指定
        (setq width
               (getreal (strcat "\nX方向(幅)を入力 [基点指定(B)] <終了>"
                                " (基点 X=" (rc-fmt (car pt1))
                                " Y=" (rc-fmt (cadr pt1)) "): ")))
        (cond
          ;; Enter → 終了
          ((null width) (setq loop nil))

          ;; B → 基点を指定し直す
          ((= width "B")
           (setq ans (getpoint "\n新しい基点を指定: "))
           (if ans (setq pt1 (list (car ans) (cadr ans) 0.0))))

          ;; 数値 → 作図
          (T
           (initget 6) ; ゼロ・負数禁止（Enterのみは許可）
           (setq height
                  (getreal (strcat "\nY方向(高さ)を入力 <" (rc-fmt width) ">: ")))
           (if (null height) (setq height width)) ; Enterのみ → 幅と同じ値

           (if (rc-make-rect pt1 width height)
             (progn
               (princ (strcat "\n作成完了: 幅=" (rc-fmt width)
                              "mm  高さ=" (rc-fmt height) "mm"))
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

(princ "\n[RC] ロード完了")
(princ "\n  RC : 基点指定 → 幅 → 高さ(Enterで幅と同じ) を連続作図（次は右へ500離れた位置）")
(princ "\n       幅の入力でEnter=終了 / B=基点を指定し直す")
(princ)