;;; 連続移動 MM（CAD純正の点指定を使う版）
;;; 目的点の指定にCAD標準の入力(getpoint)をそのまま使うので、
;;;   オブジェクトスナップ（マーカー表示つき）・オブジェクトスナップトラッキング・
;;;   極トラッキング・直交モード・座標入力・ゴムひも線 が標準のMコマンドと同じに使える。
;;; ・オブジェクトを選択 → 基点を1回指定
;;; ・クリック : その点に移動。移動後の位置が次の基点になる
;;; ・数字 : 基点→カーソル方向へ、その距離だけ移動（CAD標準のダイレクト距離入力）
;;; ・Enter/右クリック : 前回の距離で移動。向きはマウスで指定する（ゴムひも線が追従。
;;;       純正のスナップ・直交・極トラッキングも効く）。続けてEnterなら前回と同じ向き。
;;;       前回値がまだなければ終了
;;; ・U : 1回戻る（前回値も1つ前に戻る）
;;; ・Esc : 終了
;;; 前回の移動量は *MM_LastVec* に保持（再実行しても残る）
;;; ※ 標準の点指定を使う都合で、移動前のプレビュー（枠表示）は使えない。
;;;    ロック画層のオブジェクトは選択時に除外。

;; ロック画層のオブジェクトを選択から外す（除外した個数を返す）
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

(defun mm:move (ss from to)
  (command "._MOVE" ss "" "_non" from "_non" to))

(defun mm:cancel ()
  (while (> (getvar "CMDACTIVE") 0) (command)))

(defun c:MM ( / ss pt1 pt_list vec_list pt2 vec to base oldecho go rm d dp len *error*)
  ;; Esc等で中断されたときの後始末
  (defun *error* (msg)
    (mm:cancel)
    (if oldecho (setvar "CMDECHO" oldecho))
    (princ))

  (prompt "\n連続移動（クリック=移動 / 数字=距離 / Enter=前回値 / U=戻る / Esc=終了）")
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
      (setq oldecho (getvar "CMDECHO"))
      (setvar "CMDECHO" 0)
      (setq pt_list  (list pt1)
            vec_list (list *MM_LastVec*)
            go       T)

      (while go
        (setq base (car pt_list))
        (initget "Undo")
        (setq pt2 (getpoint base
                    (strcat "\n目的点を指定 または 距離を入力 [戻る(U)]"
                            (if *MM_LastVec*
                              (strcat " <前回 " (rtos (distance '(0.0 0.0 0.0) *MM_LastVec*)) ">")
                              "")
                            ": ")))
        (cond
          ;; --- 戻る ---
          ((= pt2 "Undo")
           (if (> (length pt_list) 1)
             (progn
               (mm:move ss (car pt_list) (cadr pt_list))
               (setq pt_list  (cdr pt_list))
               (setq vec_list (cdr vec_list))
               (setq *MM_LastVec* (car vec_list))
               (prompt "\n一つ前の位置に戻りました。"))
             (prompt "\nこれ以上は戻れません。")))

          ;; --- Enter：前回の距離で移動。向きはマウスで指定（なければ終了） ---
          ;;   方向の指定中はCAD純正のスナップ・直交・極トラッキングがそのまま効く。
          ;;   そのままもう一度Enter/右クリックすると、前回と同じ向きで移動する。
          ((null pt2)
           (if *MM_LastVec*
             (progn
               (setq d (distance '(0.0 0.0 0.0) *MM_LastVec*))
               (setq dp (getpoint base
                          (strcat "\n方向を指定（距離 " (rtos d) "） <前回と同じ向き>: ")))
               (cond
                 ;; Enter：前回と同じ向き
                 ((null dp) (setq vec *MM_LastVec*))
                 ;; 点：基点→その点の向きに、前回の距離だけ
                 ((listp dp)
                  (setq len (sqrt (+ (expt (- (car dp) (car base)) 2)
                                     (expt (- (cadr dp) (cadr base)) 2))))
                  (setq vec (if (< len 1e-8)
                              nil
                              (list (* d (/ (- (car dp) (car base)) len))
                                    (* d (/ (- (cadr dp) (cadr base)) len))
                                    0.0)))))
               (if vec
                 (progn
                   (setq to (mapcar '+ base vec))
                   (mm:move ss base to)
                   (setq *MM_LastVec* vec)
                   (setq vec_list (cons vec vec_list))
                   (setq pt_list  (cons to pt_list))
                   (prompt (strcat "\n前回値で移動: " (rtos d))))
                 (prompt "\n向きを指定できませんでした。")))
             (setq go nil)))

          ;; --- クリック / 距離入力で移動 ---
          ((listp pt2)
           (setq vec (mapcar '- pt2 base))
           (if (> (distance '(0.0 0.0 0.0) vec) 1e-8)
             (progn
               (mm:move ss base pt2)
               (setq *MM_LastVec* vec)
               (setq vec_list (cons vec vec_list))
               (setq pt_list  (cons pt2 pt_list))
               (prompt (strcat "\n入力値: " (rtos (distance '(0.0 0.0 0.0) vec)))))
             (prompt "\n移動量が0です。")))
        )
      )
      (setvar "CMDECHO" oldecho)
    )
  )
  (princ)
)
(princ "\nMM（連続移動・純正スナップ版）読み込み完了")
(princ)