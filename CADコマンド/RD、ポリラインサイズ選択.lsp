;; ポリラインのバウンディングボックスから (幅 高さ) を返す。失敗時は nil
(defun PD:getsize ( ent / obj minpt maxpt res )
  (setq obj (vlax-ename->vla-object ent))
  (setq res (vl-catch-all-apply 'vla-GetBoundingBox (list obj 'minpt 'maxpt)))
  (if (not (vl-catch-all-error-p res))
    (progn
      (setq minpt (vlax-safearray->list minpt)
            maxpt (vlax-safearray->list maxpt))
      (list (abs (- (car maxpt) (car minpt)))
            (abs (- (cadr maxpt) (cadr minpt))))
    )
  )
)

; 左下の点 pt(UCS)から 幅 w × 高さ h の閉じたポリラインを現在の画層に作図する
(defun PD:makerect ( pt w h / p x y )
  (setq p (trans pt 1 0)
        x (car p)
        y (cadr p))
  (entmake
    (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") '(100 . "AcDbPolyline")
          '(90 . 4) '(70 . 1) (cons 38 (caddr p))
          (list 10 x y)
          (list 10 (+ x w) y)
          (list 10 (+ x w) (+ y h))
          (list 10 x (+ y h))
    )
  )
)

(defun c:RD ( / wInput hInput ss i ent obj minpt maxpt pw ph matchSS layName layObj isVisible
               preSS sz sizeList found n pt )
  (vl-load-com)

  ;; 前回の入力値保持用（初期値設定）
  (if (null *QSP_LAST_W*) (setq *QSP_LAST_W* 1000.0))
  (if (null *QSP_LAST_H*) (setq *QSP_LAST_H* 500.0))

  ;; 選択済み（先行選択）のポリラインがあれば、そのサイズを表示
  (setq preSS (ssget "_I"))
  (if preSS
    (progn
      (setq sizeList nil
            n 0
            i 0)
      (repeat (sslength preSS)
        (setq ent (ssname preSS i))
        (setq i (1+ i))
        (if (member (cdr (assoc 0 (entget ent))) '("LWPOLYLINE" "POLYLINE"))
          (progn
            (setq n (1+ n))
            (setq sz (PD:getsize ent))
            (if sz
              (if (setq found
                         (vl-some
                           '(lambda (x)
                              (if (and (equal (car x) (car sz) 1e-4)
                                       (equal (cadr x) (cadr sz) 1e-4))
                                x))
                           sizeList))
                ;; 同サイズが既にあれば個数を加算
                (setq sizeList
                       (subst (list (car found) (cadr found) (1+ (caddr found)))
                              found sizeList))
                ;; 新しいサイズなら追加
                (setq sizeList (append sizeList (list (list (car sz) (cadr sz) 1))))
              )
            )
          )
        )
      )
      (if sizeList
        (progn
          (princ (strcat "\n選択中のポリライン: " (itoa n) " 個"))
          (foreach x sizeList
            (princ (strcat "\n  幅(X)=" (rtos (car x) 2 4)
                           "  高さ(Y)=" (rtos (cadr x) 2 4)
                           (if (> (length sizeList) 1)
                             (strcat "  (" (itoa (caddr x)) " 個)")
                             "")))
          )
          ;; 先頭のサイズを検索サイズの初期値にする（Enterでそのまま検索）
          (setq *QSP_LAST_W* (car  (car sizeList))
                *QSP_LAST_H* (cadr (car sizeList)))
        )
      )
    )
  )

  ;; 幅 (X) の入力
  (setq wInput (getreal (strcat "\n検索する幅 (X方向) を入力 <" (rtos *QSP_LAST_W* 2 4) ">: ")))
  (if wInput (setq *QSP_LAST_W* wInput))

  ;; 高さ (Y) の入力
  (setq hInput (getreal (strcat "\n検索する高さ (Y方向) を入力 <" (rtos *QSP_LAST_H* 2 4) ">: ")))
  (if hInput (setq *QSP_LAST_H* hInput))

  ;; 検索範囲 (標準: 窓選択 / 何も選択せず Enter: 図面全体)
  (sssetfirst nil nil) ;; 先行選択を解除してから窓選択する
  (princ "\n検索範囲を窓選択してください <Enter=図面全体>: ")
  (setq ss (ssget '((0 . "LWPOLYLINE,POLYLINE"))))
  (if (null ss)
    (progn
      (princ "\n図面全体を検索します。")
      (setq ss (ssget "_X" '((0 . "LWPOLYLINE,POLYLINE"))))
    )
  )

  ;; サイズ・画層状態判定・一括選択
  (setq matchSS (ssadd))
  (if ss
    (progn
      (repeat (setq i (sslength ss))
        (setq ent (ssname ss (setq i (1- i))))
        (setq obj (vlax-ename->vla-object ent))
        
        ;; 画層の状態チェック (非表示/フリーズ/ロックの判定)
        (setq layName (vla-get-Layer obj))
        (setq layObj (vla-item (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))) layName))
        
        ;; 可視状態（フリーズされておらず、かつ非表示でない）かつ非ロックか確認
        (setq isVisible (and (= (vla-get-Freeze layObj) :vlax-false)
                             (= (vla-get-LayerOn layObj) :vlax-true)
                             (= (vla-get-Lock layObj) :vlax-false)))

        (if isVisible
          (progn
            ;; 幅(X)と高さ(Y)を算出
            (setq sz (PD:getsize ent))
            (setq pw (if sz (car sz)  nil))
            (setq ph (if sz (cadr sz) nil))

            ;; 完全一致の判定
            (if (and pw ph
                     (equal pw *QSP_LAST_W* 1e-4)
                     (equal ph *QSP_LAST_H* 1e-4))
              (ssadd ent matchSS)
            )
          )
        )
      )
      
    )
  )

  ;; 該当があれば選択、なければ作図
  (if (> (sslength matchSS) 0)
    (progn
      (sssetfirst nil matchSS)
      (princ (strcat "\n" (itoa (sslength matchSS)) " 個のポリラインを選択しました。"))
    )
    (progn
      (princ "\n該当するポリラインは見つかりませんでした。")
      (if (and (> *QSP_LAST_W* 0.0) (> *QSP_LAST_H* 0.0))
        (if (setq pt (getpoint "\n作図する左下の点を指定 <Enter=作図しない>: "))
          (PD:makerect pt *QSP_LAST_W* *QSP_LAST_H*)
        )
        (princ "\n幅と高さが0以下のため作図できません。")
      )
    )
  )
  (princ)
)