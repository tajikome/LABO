(vl-load-com)

;; 画面上の見た目の色を返す
;; (ByLayer は画層の色に置き換え、ByBlock は 7 として扱う)
(defun sc:get-color (ent / data color ldata)
  (setq data  (entget ent)
        color (cdr (assoc 62 data)))
  (cond
    ;; オブジェクトに True Color が指定されている
    ((assoc 420 data) (list "RGB" (cdr (assoc 420 data))))
    ;; ByLayer
    ((or (null color) (= color 256))
     (setq ldata (entget (tblobjname "LAYER" (cdr (assoc 8 data)))))
     (if (assoc 420 ldata)
       (list "RGB" (cdr (assoc 420 ldata)))
       (abs (cdr (assoc 62 ldata)))
     )
    )
    ;; ByBlock
    ((= color 0) 7)
    ;; 色番号
    (T color)
  )
)

;; 非表示・フリーズ画層でなければ T
(defun sc:visible-p (ent / ldata)
  (setq ldata (tblsearch "LAYER" (cdr (assoc 8 (entget ent)))))
  (and (> (cdr (assoc 62 ldata)) 0)
       (= 0 (logand 1 (cdr (assoc 70 ldata))))
  )
)

(defun c:SCOLOR (/ base colors ent color area result all i)

  ;; 1. 基準オブジェクトを複数選択
  (princ "\n基準色を取得するオブジェクトを選択してください: ")
  (setq base (ssget))

  (if base
    (progn

      ;; 2. 色を取得
      (setq colors nil
            i 0)

      (repeat (sslength base)
        (setq ent (ssname base i))
        (setq color (sc:get-color ent))

        (if (not (member color colors))
          (setq colors (cons color colors))
        )

        (setq i (1+ i))
      )

      ;; 3. 検索範囲を指定
      (princ "\n検索範囲を窓選択してください。Enterで図面全体: ")
      (setq area (ssget))

      (if area
        (setq all area)
        ;; 図面全体 = 現在の空間のみ
        (setq all (ssget "_X"
                         (list (cons 410
                                     (if (= 1 (getvar "CVPORT"))
                                       (getvar "CTAB")
                                       "Model"
                                     )
                               )
                         )
                  )
        )
      )

      ;; 4. 同色オブジェクトを抽出
      (setq result (ssadd)
            i 0)

      (if all
        (repeat (sslength all)
          (setq ent (ssname all i))

          (if (and (sc:visible-p ent)
                   (member (sc:get-color ent) colors)
              )
            (ssadd ent result)
          )

          (setq i (1+ i))
        )
      )

      ;; 5. 選択結果を反映
      (if (> (sslength result) 0)
        (progn
          (sssetfirst nil result)
          (princ
            (strcat "\n完了: "
              (itoa (sslength result))
              "個選択しました。"
            )
          )
        )
        (princ "\n該当するオブジェクトはありません。")
      )
    )
    (princ "\n基準オブジェクトが選択されていません。")
  )

  (princ)
)

(princ "\nコマンド: SCOLOR")
(princ)