;;; =========================================================================
;;; コマンド名: DDD
;;; 概要: 部屋の内側をクリックするだけで、境界を自動検出して内寸の寸法線を
;;;       部屋の内側に自動作図します。(BOOの境界作成 + ALL-IN-DIMの寸法作図)
;;; -------------------------------------------------------------------------
;;; 【主な機能】
;;;  1. 壁で囲まれた内側をクリック → 境界ポリラインを自動作成(-BOUNDARY)
;;;  2. 同一直線上の余分な頂点を自動で統合(BOOでの頂点削除作業が不要)
;;;  3. 柱などの島(内側の閉じた図形)は無視し、最外周の内寸のみを作図
;;;  4. 寸法線は必ず部屋の内側に配置(ポリラインの向きに依存しない)
;;;  5. モード: [全辺] 全ての辺に作図 / [縦横] 最長の水平辺・垂直辺のみ
;;;  6. 作成した境界ポリラインは自動削除(オプションで残せます)
;;;  7. 連続して複数の部屋を処理可能(Enterで終了)
;;;  8. 取り消し: 終了後は Ctrl+Z(UNDO)で1回のクリック分ずつ戻せます。
;;;     コマンド実行中はオプション(U)で直前の部屋の寸法を取り消せます。
;;; -------------------------------------------------------------------------
;;; 【注意】
;;;  ・寸法スタイルは現在のもの、画層は現在の画層で作図されます。
;;;  ・円弧の辺は寸法を作図しません(件数を表示します)。
;;;  ・壁に隙間があって境界が作れない場合は、クリック位置から上下左右の壁までを
;;;    直接測定し、壁が見つかった方向(両側が揃った軸)だけ寸法を作図します。
;;;    隙間側の先に別の壁(隣室など)があると、それを拾うことがあります。
;;;    測定値を表示するので確認してください。探索距離はオプション(S)で変更可能。
;;;  ・隙間時はブロック内の線も壁として扱います。室内の家具ブロックを拾う場合は
;;;    オプション(B)でOFFにしてください。
;;;  ・隙間の場所自体を確認したい場合は BOO を使ってください。
;;; =========================================================================

;;; --- 設定の初期値(再ロードしても前回値を保持) ---
(if (null *RIN-OFFSET*) (setq *RIN-OFFSET* 150.0)) ; 壁から寸法線までの距離
(if (null *RIN-MODE*)   (setq *RIN-MODE* "All"))   ; "All"=全辺 / "Rect"=縦横のみ
(if (null *RIN-MAXD*)   (setq *RIN-MAXD* 15000.0)) ; 隙間時の壁探索距離
(if (null *RIN-BLOCK*)  (setq *RIN-BLOCK* "ON"))   ; 隙間時にブロック内の壁も測る
(if (null *RIN-AXIS*)   (setq *RIN-AXIS* "Both"))  ; "Both"=XY両方 / "X"=横のみ / "Y"=縦のみ
;; *RIN-KEEP* : T なら境界ポリラインを残す(初期値 nil=削除)

;;; -------------------------------------------------------------------------
;;; 補助関数: LWPOLYLINEのDXFデータから (座標 バルジ) のリストを取得
;;; -------------------------------------------------------------------------
(defun RIN:get-verts (eg / verts)
  (foreach it eg
    (cond
      ((= (car it) 10)
       (setq verts (cons (list (list (cadr it) (caddr it)) 0.0) verts)))
      ((and (= (car it) 42) verts)
       (setq verts (cons (list (car (car verts)) (cdr it)) (cdr verts))))
    )
  )
  (reverse verts)
)

;;; -------------------------------------------------------------------------
;;; 補助関数: 前後の頂点と同一直線上(直線辺のみ)かどうか
;;; -------------------------------------------------------------------------
(defun RIN:collinear-p (prv cur nxt tol / p0 p1 p2 v1x v1y v2x v2y cr dt d)
  (and
    (< (abs (cadr prv)) 1e-9)
    (< (abs (cadr cur)) 1e-9)
    (progn
      (setq p0 (car prv) p1 (car cur) p2 (car nxt))
      (setq v1x (- (car p1) (car p0))  v1y (- (cadr p1) (cadr p0))
            v2x (- (car p2) (car p1))  v2y (- (cadr p2) (cadr p1)))
      (setq cr (- (* v1x v2y) (* v1y v2x))
            dt (+ (* v1x v2x) (* v1y v2y))
            d  (distance p0 p2))
      (and (> d 1e-9) (>= dt -1e-9) (< (/ (abs cr) d) tol))
    )
  )
)

;;; -------------------------------------------------------------------------
;;; 補助関数: 同じ位置に重なった頂点を1つにする(角が消えるのを防ぐ)
;;; -------------------------------------------------------------------------
(defun RIN:remove-dup (verts tol / out v)
  (foreach v verts
    (if (and out (< (distance (car (car out)) (car v)) tol))
      (setq out (cons v (cdr out)))   ; 後側の頂点(次の辺のバルジを持つ)を残す
      (setq out (cons v out))
    )
  )
  (setq out (reverse out))
  (if (and (> (length out) 1)
           (< (distance (car (car out)) (car (last out))) tol))
    (setq out (reverse (cdr (reverse out))))
  )
  out
)

;;; -------------------------------------------------------------------------
;;; 補助関数: 指定図形より後に作成された図形を取得(属性・頂点などの子図形は除外)
;;; -------------------------------------------------------------------------
(defun RIN:new-ents (lastEnt / e out)
  (setq e (if lastEnt (entnext lastEnt) (entnext)))
  (while e
    (if (not (member (cdr (assoc 0 (entget e))) '("ATTRIB" "VERTEX" "SEQEND")))
      (setq out (cons e out))
    )
    (setq e (entnext e))
  )
  out
)

;;; -------------------------------------------------------------------------
;;; 補助関数: 画層の状態
;;; -------------------------------------------------------------------------
(defun RIN:frozen-p (name)
  (= 1 (logand 1 (cdr (assoc 70 (tblsearch "LAYER" name)))))
)
(defun RIN:visible-layer-p (name)
  (and (not (RIN:frozen-p name))
       (>= (cdr (assoc 62 (tblsearch "LAYER" name))) 0))
)

;;; -------------------------------------------------------------------------
;;; 補助関数: 図形の外形が測定範囲(WCS)に掛かるか
;;; -------------------------------------------------------------------------
(defun RIN:near-p (obj segs / mn mx r)
  (setq r (vl-catch-all-apply 'vla-getboundingbox (list obj 'mn 'mx)))
  (if (vl-catch-all-error-p r)
    T
    (progn
      (setq mn (vlax-safearray->list mn)
            mx (vlax-safearray->list mx))
      (vl-some
        '(lambda (g)
           (and (<= (car mn) (+ (cadr g) 1e-6))  (>= (car mx) (- (car g) 1e-6))
                (<= (cadr mn) (+ (cadddr g) 1e-6)) (>= (cadr mx) (- (caddr g) 1e-6))))
        segs)
    )
  )
)

;;; -------------------------------------------------------------------------
;;; 補助関数: ブロックを一時的に分解して壁候補を取り出す(入れ子にも対応)
;;;           分解した図形は RIN:cleanup で削除。元のブロックは変更しない。
;;; -------------------------------------------------------------------------
(defun RIN:explode (blk blkLay segs / res o typ lay out)
  (setq res (vl-catch-all-apply 'vlax-invoke (list blk 'Explode)))
  (if (vl-catch-all-error-p res)
    (setq *RIN-SKIP* (1+ *RIN-SKIP*))   ; 尺度がXYで異なる・分解不可など
    (progn
      (setq *RIN-TEMP* (append res *RIN-TEMP*))
      (foreach o res
        (setq typ (vla-get-objectname o)
              lay (vla-get-layer o))
        (if (= lay "0") (setq lay blkLay))   ; 画層0はブロックの画層に従う
        (if (and (= (vla-get-visible o) :vlax-true)
                 (not (RIN:frozen-p lay)))
          (cond
            ((= typ "AcDbBlockReference")
             (if (RIN:near-p o segs)
               (setq out (append (RIN:explode o lay segs) out))))
            ((and (member typ '("AcDbLine" "AcDbPolyline" "AcDb2dPolyline" "AcDbArc"
                                "AcDbCircle" "AcDbEllipse" "AcDbSpline"))
                  (RIN:visible-layer-p lay))
             (setq out (cons o out)))
          )
        )
      )
    )
  )
  out
)

;;; -------------------------------------------------------------------------
;;; 補助関数: 一時図形の削除と、画層ロックの復元
;;; -------------------------------------------------------------------------
(defun RIN:cleanup ()
  (foreach o *RIN-TEMP* (vl-catch-all-apply 'vla-delete (list o)))
  (foreach l *RIN-LOCKED* (vl-catch-all-apply 'vla-put-lock (list l :vlax-true)))
  (setq *RIN-TEMP* nil *RIN-LOCKED* nil)
)

;;; -------------------------------------------------------------------------
;;; 補助関数: 画面の表示範囲に関係なく、現在の空間の壁候補を集める
;;;           (非表示・フリーズ画層の図形は除く)
;;; -------------------------------------------------------------------------
(defun RIN:wall-list (segs / types ss i en obj lay out)
  (setq types "LINE,LWPOLYLINE,POLYLINE,ARC,CIRCLE,ELLIPSE,SPLINE")
  (if (= *RIN-BLOCK* "ON")
    (progn
      (setq types (strcat types ",INSERT"))
      ;; ロック画層は分解した図形を削除できないため、一時的に解除する
      (vlax-for l (vla-get-layers (vla-get-activedocument (vlax-get-acad-object)))
        (if (= (vla-get-lock l) :vlax-true)
          (progn
            (vla-put-lock l :vlax-false)
            (setq *RIN-LOCKED* (cons l *RIN-LOCKED*))
          )
        )
      )
    )
  )
  (setq *RIN-SKIP* 0
        ss (ssget "_X" (list (cons 0 types)
                             (cons 410 (if (= 1 (getvar "CVPORT")) (getvar "CTAB") "Model")))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq en  (ssname ss i)
              lay (cdr (assoc 8 (entget en))))
        (if (/= 1 (cdr (assoc 60 (entget en))))     ; 図形単位の非表示でない
          (if (= (cdr (assoc 0 (entget en))) "INSERT")
            (progn
              (setq obj (vlax-ename->vla-object en))
              (if (and (not (RIN:frozen-p lay)) (RIN:near-p obj segs))
                (setq out (append (RIN:explode obj lay segs) out))
              )
            )
            (if (RIN:visible-layer-p lay)
              (setq out (cons (vlax-ename->vla-object en) out))
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  out
)

;;; -------------------------------------------------------------------------
;;; 補助関数: 同一直線上の余分な頂点を除去して「角」の頂点だけにする
;;; -------------------------------------------------------------------------
(defun RIN:reduce (verts tol / n i out)
  (setq verts (RIN:remove-dup verts tol))
  (setq n (length verts) i 0)
  (while (< i n)
    (if (not (RIN:collinear-p (nth (rem (+ i n -1) n) verts)
                              (nth i verts)
                              (nth (rem (1+ i) n) verts)
                              tol))
      (setq out (cons (nth i verts) out))
    )
    (setq i (1+ i))
  )
  (reverse out)
)

;;; -------------------------------------------------------------------------
;;; 補助関数: 符号付き面積(正=反時計回り)
;;; -------------------------------------------------------------------------
(defun RIN:signed-area (verts / n i a p q)
  (setq n (length verts) i 0 a 0.0)
  (while (< i n)
    (setq p (car (nth i verts))
          q (car (nth (rem (1+ i) n) verts)))
    (setq a (+ a (- (* (car p) (cadr q)) (* (car q) (cadr p)))))
    (setq i (1+ i))
  )
  (/ a 2.0)
)

;;; -------------------------------------------------------------------------
;;; 補助関数: 辺が選択中の寸法方向(現在のUCS基準)に当たるか
;;;           斜めの辺は傾きの小さい方の方向として扱う
;;; -------------------------------------------------------------------------
(defun RIN:axis-ok (ed ent elev / u1 u2 horiz)
  (if (= *RIN-AXIS* "Both")
    T
    (progn
      (setq u1 (trans (list (car (car ed)) (cadr (car ed)) elev) ent 1)
            u2 (trans (list (car (cadr ed)) (cadr (cadr ed)) elev) ent 1)
            horiz (>= (abs (- (car u2) (car u1))) (abs (- (cadr u2) (cadr u1)))))
      (if (= *RIN-AXIS* "X") horiz (not horiz))
    )
  )
)

;;; -------------------------------------------------------------------------
;;; 補助関数: 1辺の整列寸法を内側に作図
;;; -------------------------------------------------------------------------
(defun RIN:dim-edge (ent elev p1 p2 ccw / ang mid nrm dp u1 u2 u3)
  (setq ang (angle p1 p2)
        mid (list (/ (+ (car p1) (car p2)) 2.0)
                  (/ (+ (cadr p1) (cadr p2)) 2.0))
        nrm (if ccw (+ ang (/ pi 2.0)) (- ang (/ pi 2.0)))
        dp  (polar mid nrm *RIN-OFFSET*))
  ;; OCS → 現在のUCS へ変換
  (setq u1 (trans (list (car p1) (cadr p1) elev) ent 1)
        u2 (trans (list (car p2) (cadr p2) elev) ent 1)
        u3 (trans (list (car dp) (cadr dp) elev) ent 1))
  (command "_.dimaligned" "_non" u1 "_non" u2 "_non" u3)
)

;;; -------------------------------------------------------------------------
;;; 補助関数: 指定点から指定角度(UCS)方向へ最初に当たる壁の交点を返す(なければnil)
;;; -------------------------------------------------------------------------
(defun RIN:ray-hit (walls pt ang maxd / far obj ray rayObj res lst tmp d best bestD)
  (setq far (polar pt ang maxd))
  (if walls
    (progn
      ;; 一時的な光線用LINE(WCS)を作成して交点を求める
      (setq ray (entmakex (list '(0 . "LINE")
                                (cons 10 (trans pt 1 0))
                                (cons 11 (trans far 1 0)))))
      (if ray
        (progn
          (setq rayObj (vlax-ename->vla-object ray))
          (foreach obj walls
            (setq res (vl-catch-all-apply 'vlax-invoke (list obj 'IntersectWith rayObj 0)))
            (if (and res (not (vl-catch-all-error-p res)))
              (progn
                (setq lst res)
                (while (>= (length lst) 3)
                  (setq tmp (trans (list (car lst) (cadr lst) (caddr lst)) 0 1))
                  (setq d (distance (list (car pt) (cadr pt)) (list (car tmp) (cadr tmp))))
                  (if (and (> d 1e-6) (or (null bestD) (< d bestD)))
                    (setq bestD d
                          best (list (car tmp) (cadr tmp) (caddr pt)))
                  )
                  (setq lst (cdddr lst))
                )
              )
            )
          )
          (entdel ray)
        )
      )
    )
  )
  best
)

;;; -------------------------------------------------------------------------
;;; 隙間がある場合の処理: クリック位置から上下左右の壁までを測って寸法作図
;;; -------------------------------------------------------------------------
(defun RIN:room-ray (pt / segs a p q walls hR hL hU hD cnt)
  ;; 測定する方向の測定線の範囲(WCS)
  (foreach a (append
               (if (/= *RIN-AXIS* "Y") (list 0.0 pi))
               (if (/= *RIN-AXIS* "X") (list (/ pi 2.0) (* pi 1.5))))
    (setq p (trans pt 1 0)
          q (trans (polar pt a *RIN-MAXD*) 1 0)
          segs (cons (list (min (car p) (car q)) (max (car p) (car q))
                           (min (cadr p) (cadr q)) (max (cadr p) (cadr q)))
                     segs))
  )
  (setq cnt 0
        walls (RIN:wall-list segs))
  (if (/= *RIN-AXIS* "Y")
    (setq hR (RIN:ray-hit walls pt 0.0 *RIN-MAXD*)
          hL (RIN:ray-hit walls pt pi *RIN-MAXD*)))
  (if (/= *RIN-AXIS* "X")
    (setq hU (RIN:ray-hit walls pt (/ pi 2.0) *RIN-MAXD*)
          hD (RIN:ray-hit walls pt (* pi 1.5) *RIN-MAXD*)))
  (RIN:cleanup)
  (if (> *RIN-SKIP* 0)
    (princ (strcat "\n※ 分解できないブロック " (itoa *RIN-SKIP*) " 個は測っていません。"))
  )

  ;; 横方向(左右の壁が両方見つかった場合のみ)
  (if (/= *RIN-AXIS* "Y")
    (if (and hL hR)
      (progn
        (command "_.dimaligned" "_non" hL "_non" hR "_non"
                 (list (/ (+ (car hL) (car hR)) 2.0) (+ (cadr pt) *RIN-OFFSET*) (caddr pt)))
        (setq cnt (1+ cnt))
        (princ (strcat "
  横(内寸): " (rtos (distance hL hR) 2 0)))
      )
      (princ (strcat "
  ※ 横は作図不可(壁なし: "
                     (if hL "" "左 ") (if hR "" "右") ")"))
    )
  )

  ;; 縦方向(上下の壁が両方見つかった場合のみ)
  (if (/= *RIN-AXIS* "X")
    (if (and hD hU)
      (progn
        (command "_.dimaligned" "_non" hD "_non" hU "_non"
                 (list (+ (car pt) *RIN-OFFSET*) (/ (+ (cadr hD) (cadr hU)) 2.0) (caddr pt)))
        (setq cnt (1+ cnt))
        (princ (strcat "
  縦(内寸): " (rtos (distance hD hU) 2 0)))
      )
      (princ (strcat "
  ※ 縦は作図不可(壁なし: "
                     (if hD "" "下 ") (if hU "" "上") ")"))
    )
  )
  cnt
)

;;; -------------------------------------------------------------------------
;;; 本体: 指定点の部屋について境界作成 → 内寸作図。作図した寸法数を返す
;;; -------------------------------------------------------------------------
(defun RIN:room (pt / lastEnt e typ cand best bestA a eg elev verts ccw
                      n i v1 v2 edges arcCnt hEd vEd hLen vLen dx dy len sel cnt oldHp)
  (setq cnt 0)

  ;; 1. 境界の自動作成
  (setq lastEnt (entlast))
  ;; 境界の種類がリージョン設定でもポリラインで作成する
  (setq oldHp (getvar "HPBOUND"))
  (if oldHp (setvar "HPBOUND" 1))
  (command "_.-boundary" pt "")
  (while (> (getvar "CMDACTIVE") 0) (command ""))
  (if oldHp (setvar "HPBOUND" oldHp))

  ;; 2. 新しく作られたポリラインを収集
  (foreach e (RIN:new-ents lastEnt)
    (setq typ (cdr (assoc 0 (entget e))))
    (if (member typ '("LWPOLYLINE" "POLYLINE"))
      (setq cand (cons e cand))
    )
  )

  (if (null cand)
    (progn
      (princ "\n※ 壁に隙間がある可能性があります。クリック位置から壁までを直接測ります。")
      (setq cnt (RIN:room-ray pt))
    )
    (progn
      ;; 3. 最も面積の大きいもの(=最外周)を採用し、島は削除
      (foreach c cand
        (setq a (vl-catch-all-apply 'vla-get-area (list (vlax-ename->vla-object c))))
        (if (and (numberp a) (or (null best) (> a bestA)))
          (setq best c bestA a)
        )
      )
      (if (null best) (setq best (car cand)))
      (foreach c cand (if (not (eq c best)) (entdel c)))

      ;; 旧形式ポリラインは軽量ポリラインへ変換
      (if (/= (cdr (assoc 0 (entget best))) "LWPOLYLINE")
        (progn
          (command "_.convertpoly" "_L" best "")
          (setq best (entlast))
        )
      )

      (if (/= (cdr (assoc 0 (entget best))) "LWPOLYLINE")
        (progn
          (princ "\n※ 境界を取得できませんでした。")
          (entdel best)
        )
        (progn
          ;; 4. 頂点取得 → 余分な頂点を統合
          (setq eg    (entget best)
                elev  (if (assoc 38 eg) (cdr (assoc 38 eg)) 0.0)
                verts (RIN:reduce (RIN:get-verts eg) 0.1))

          (if (< (length verts) 3)
            (princ "\n※ 頂点が足りないため作図できません。")
            (progn
              (setq ccw (> (RIN:signed-area verts) 0.0))

              ;; 5. 辺リストを作成 (始点 終点 バルジ)
              (setq n (length verts) i 0)
              (while (< i n)
                (setq v1 (nth i verts)
                      v2 (nth (rem (1+ i) n) verts))
                (setq edges (cons (list (car v1) (car v2) (cadr v1)) edges))
                (setq i (1+ i))
              )
              (setq edges (reverse edges))

              ;; 円弧の辺と極小の辺は対象外
              (setq arcCnt 0)
              (foreach ed edges
                (if (> (abs (caddr ed)) 1e-9) (setq arcCnt (1+ arcCnt)))
              )
              (setq edges
                (vl-remove-if
                  '(lambda (ed)
                     (or (> (abs (caddr ed)) 1e-9)
                         (< (distance (car ed) (cadr ed)) 1.0)))
                  edges))

              ;; 6. モードに応じて作図対象を決定
              (if (= *RIN-MODE* "Rect")
                (progn
                  (setq hLen 0.0 vLen 0.0 hEd nil vEd nil)
                  (foreach ed edges
                    (setq dx  (abs (- (car (cadr ed)) (car (car ed))))
                          dy  (abs (- (cadr (cadr ed)) (cadr (car ed))))
                          len (distance (car ed) (cadr ed)))
                    (if (and (< dy (* len 0.001)) (> len hLen))
                      (setq hEd ed hLen len))
                    (if (and (< dx (* len 0.001)) (> len vLen))
                      (setq vEd ed vLen len))
                  )
                  (setq sel (vl-remove nil (list hEd vEd)))
                )
                (setq sel edges)
              )

              ;; 寸法方向(XY/X/Y)で絞り込み
              (setq sel (vl-remove-if-not
                          '(lambda (ed) (RIN:axis-ok ed best elev))
                          sel))

              ;; 7. 寸法作図
              (foreach ed sel
                (RIN:dim-edge best elev (car ed) (cadr ed) ccw)
                (setq cnt (1+ cnt))
              )

              (if (> arcCnt 0)
                (princ (strcat "\n※ 円弧の辺 " (itoa arcCnt) " 箇所は作図していません。"))
              )
            )
          )

          ;; 8. 境界ポリラインの後始末
          (if (and (not *RIN-KEEP*) (entget best))
            (entdel best)
          )
        )
      )
    )
  )
  cnt
)

;;; -------------------------------------------------------------------------
;;; 補助関数: 現在の設定を一覧表示
;;; -------------------------------------------------------------------------
(defun RIN:show-settings ()
  (princ "\n----------------------------------------")
  (princ (strcat "\n  方向(A)     : " (cond ((= *RIN-AXIS* "X") "横のみ")
                                           ((= *RIN-AXIS* "Y") "縦のみ")
                                           (T "両方"))))
  (princ (strcat "\n  モード(M)   : " (if (= *RIN-MODE* "Rect") "縦横の最長辺のみ" "全辺")))
  (princ (strcat "\n  位置(O)     : 壁から " (rtos *RIN-OFFSET* 2 0)))
  (princ (strcat "\n  ブロック(B) : " (if (= *RIN-BLOCK* "ON") "壁として測る" "測らない")))
  (princ (strcat "\n  探索距離(S) : " (rtos *RIN-MAXD* 2 0)))
  (princ (strcat "\n  境界(K)     : " (if *RIN-KEEP* "残す" "削除")))
  (princ "\n----------------------------------------")
  (princ)
)

;;; -------------------------------------------------------------------------
;;; メインコマンド
;;; -------------------------------------------------------------------------
(defun c:DDD ( / *error* oldCmdecho oldOsmode undoOpen loopFlag pt cnt total d m
                 history lastBefore newEnts e)
  (vl-load-com)

  (defun *error* (msg)
    (repeat 3 (if (> (getvar "CMDACTIVE") 0) (command)))
    (RIN:cleanup)
    (if undoOpen (command "_.undo" "_end"))
    (if oldCmdecho (setvar "CMDECHO" oldCmdecho))
    (if oldOsmode (setvar "OSMODE" oldOsmode))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*QUIT*")))
      (princ (strcat "\nエラー: " msg))
    )
    (princ "\n■ DDD を中断しました。")
    (princ)
  )

  (setq oldCmdecho (getvar "CMDECHO")
        oldOsmode  (getvar "OSMODE"))
  (setvar "CMDECHO" 0)
  (setvar "OSMODE" 0)

  (princ "\n■ DDD:部屋内寸 自動作図")
  (RIN:show-settings)

  (setq loopFlag T total 0 history nil)
  (while loopFlag
    (initget "Offset Mode Keep Search Block Axis Undo")
    (setq pt (getpoint "\n部屋の内側をクリック [方向(A)/モード(M)/位置(O)/ブロック(B)/探索距離(S)/境界(K)/戻す(U)] <終了>: "))
    (cond
      ;; Enter → 終了
      ((null pt) (setq loopFlag nil))

      ;; キーワード
      ((= (type pt) 'STR)
       (cond
         ((= pt "Offset")
          (initget 6)
          (setq d (getdist (strcat "\n壁から寸法線までの距離 <" (rtos *RIN-OFFSET* 2 1) ">: ")))
          (if d (setq *RIN-OFFSET* d))
          (RIN:show-settings)
         )
         ((= pt "Mode")
          (initget "All Rect")
          (setq m (getkword (strcat "\nモード [全辺(All)/縦横の最長辺のみ(Rect)] <"
                                    (if (= *RIN-MODE* "Rect") "Rect" "All") ">: ")))
          (if m (setq *RIN-MODE* m))
          (RIN:show-settings)
         )
         ((= pt "Keep")
          (setq *RIN-KEEP* (not *RIN-KEEP*))
          (RIN:show-settings)
         )
         ((= pt "Undo")
          (if history
            (progn
              (foreach e (car history)
                (if (not (vlax-erased-p (vlax-ename->vla-object e)))
                  (entdel e)
                )
              )
              (setq history (cdr history))
              (princ "\n→ 直前の部屋の寸法を取り消しました。")
            )
            (princ "\n※ 取り消せる寸法がありません。")
          )
         )
         ((= pt "Block")
          (setq *RIN-BLOCK* (if (= *RIN-BLOCK* "ON") "OFF" "ON"))
          (RIN:show-settings)
         )
         ((= pt "Axis")
          (initget "Both X Y")
          (setq m (getkword (strcat "\n寸法方向 [両方(B)/横(X)/縦(Y)] <"
                                    (cond ((= *RIN-AXIS* "X") "横") ((= *RIN-AXIS* "Y") "縦") (T "両方")) ">: ")))
          (if m (setq *RIN-AXIS* m))
          (RIN:show-settings)
         )
         ((= pt "Search")
          (initget 6)
          (setq d (getdist (strcat "\n隙間がある場合の壁の探索距離 <" (rtos *RIN-MAXD* 2 0) ">: ")))
          (if d (setq *RIN-MAXD* d))
          (RIN:show-settings)
         )
       )
      )

      ;; 点 → 部屋の内寸を作図
      ((= (type pt) 'LIST)
       (setq lastBefore (entlast))
       (setq undoOpen T)
       (command "_.undo" "_begin")
       (setq cnt (RIN:room pt))
       (command "_.undo" "_end")
       (setq undoOpen nil)
       ;; 今回作成された図形を履歴に記録(U用)
       (setq newEnts (RIN:new-ents lastBefore))
       (if newEnts (setq history (cons newEnts history)))
       (setq total (+ total cnt))
       (if (> cnt 0)
         (princ (strcat "\n→ 寸法を " (itoa cnt) " 本作図しました。"))
       )
      )
    )
  )

  (setvar "CMDECHO" oldCmdecho)
  (setvar "OSMODE" oldOsmode)
  (princ (strcat "\n■ DDD 終了(寸法 合計 " (itoa total) " 本)"))
  (princ)
)

;;; ロード時メッセージ
(princ "\n■ 部屋内寸 自動作図を読み込みました。コマンド: DDD")
(princ)