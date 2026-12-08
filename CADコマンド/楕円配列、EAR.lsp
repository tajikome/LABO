;; EAR : クリックしたブロックを楕円(曲線)に沿って個数指定で配置
(vl-load-com)

(defun c:EAR ( / *error* doc blk crv e n ans len stp i d pt obj ins tan lst)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))

  (defun *error* (msg)
    (vla-EndUndoMark doc)
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*,*キャンセル*")))
      (princ (strcat "\nエラー: " msg))
    )
    (princ)
  )

  ;; 1. ブロックをクリック
  (while (not blk)
    (setq e (car (entsel "\n配置するブロックをクリック: ")))
    (if (and e (= (cdr (assoc 0 (entget e))) "INSERT"))
      (setq blk (vlax-ename->vla-object e))
      (princ "\nブロックを選択してください。")
    )
  )

  ;; 2. 楕円をクリック
  (while (not crv)
    (setq e (car (entsel "\n楕円をクリック: ")))
    (if (and e (member (cdr (assoc 0 (entget e))) '("ELLIPSE" "CIRCLE" "ARC" "LWPOLYLINE" "SPLINE")))
      (setq crv e)
      (princ "\n楕円などの曲線を選択してください。")
    )
  )

  ;; 3. 個数
  (initget 6)
  (setq n (getint (strcat "\n個数を入力 <" (itoa (if *ear_n* *ear_n* 8)) ">: ")))
  (if (not n) (setq n (if *ear_n* *ear_n* 8)))
  (setq *ear_n* n)

  ;; 4. 回転の有無
  (if (not *ear_rot*) (setq *ear_rot* "Y"))
  (initget "Y N")
  (setq ans (getkword (strcat "\n曲線に合わせて回転しますか [はい(Y)/いいえ(N)] <" *ear_rot* ">: ")))
  (if ans (setq *ear_rot* ans))

  ;; 5. 配置 (閉じた曲線は n 等分、開いた曲線は両端を含む)
  (setq len (vlax-curve-getDistAtParam crv (vlax-curve-getEndParam crv)))
  (setq stp (cond
              ((vlax-curve-isClosed crv) (/ len n))
              ((> n 1) (/ len (1- n)))
              (t 0.0)
            )
  )
  (setq ins (vlax-get blk 'InsertionPoint))

  (vla-StartUndoMark doc)
  (setq i 0)
  (repeat n
    (setq d (min len (* i stp)))
    (setq pt (vlax-curve-getPointAtDist crv d))
    (setq obj (vla-Copy blk))
    (vla-Move obj (vlax-3d-point ins) (vlax-3d-point pt))
    (if (= *ear_rot* "Y")
      (progn
        (setq tan (vlax-curve-getFirstDeriv crv (vlax-curve-getParamAtDist crv d)))
        (vla-Rotate obj (vlax-3d-point pt) (angle '(0.0 0.0 0.0) tan))
      )
    )
    (setq lst (cons (cons obj pt) lst))
    (setq i (1+ i))
  )
  (princ (strcat "\n" (itoa n) "個 配置しました。"))

  ;; 6. 仕上げ: 全ブロックを各基点で90度ずつ回転 (Enterで確定)
  (while (progn
           (initget "R L")
           (setq ans (getkword "\n向きを変更 [左90度(L)/右90度(R)] <Enterで確定>: "))
         )
    (foreach x lst
      (vla-Rotate (car x) (vlax-3d-point (cdr x))
                  (if (= ans "L") (/ pi 2.0) (/ pi -2.0))
      )
    )
  )
  (vla-EndUndoMark doc)
  (princ)
)

(princ "\nコマンド: EAR (楕円配列)")
(princ)