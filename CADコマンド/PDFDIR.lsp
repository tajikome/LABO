;;; PDFDIR.lsp
;;; 印刷/PDF出力の直前に「印刷ファイルのデフォルトの場所」を現在の図面フォルダへ設定する
;;; PDFDIR    : 有効化(ロード時にも自動で有効)+現在の設定パスを表示
;;; PDFDIROFF : 無効化(設定は空白に戻す)

(vl-load-com)

(setq *pdfdir-cmds*
  '("PLOT" "-PLOT" "PUBLISH" "-PUBLISH" "EXPORTPDF" "EXPORT" "-EXPORT"))

(defun pdfdir:out ()
  (vla-get-Output (vla-get-Preferences (vlax-get-acad-object))))

;; 設定を書き込む。失敗時はエラー内容を返す
(defun pdfdir:set (path / r)
  (setq r (vl-catch-all-apply 'vla-put-DefaultPlotToFilePath
                              (list (pdfdir:out) path)))
  (if (vl-catch-all-error-p r)
    (vl-catch-all-error-message r)
    nil))

;; 現在の設定値を読み戻す
(defun pdfdir:get ( / r)
  (setq r (vl-catch-all-apply 'vla-get-DefaultPlotToFilePath
                              (list (pdfdir:out))))
  (if (vl-catch-all-error-p r)
    (strcat "(取得エラー: " (vl-catch-all-error-message r) ")")
    r))

;; 図面フォルダを設定し、結果を表示
(defun pdfdir:update ( / dir err)
  (setq dir (getvar "DWGPREFIX"))
  (cond
    ((or (not dir) (= dir "") (not (vl-file-directory-p dir)))
     (princ "\nPDFDIR: 図面が未保存のため設定をスキップしました"))
    (t
     (setq dir (vl-string-right-trim "\\" dir))
     (setq err (pdfdir:set dir))
     (if err
       (princ (strcat "\nPDFDIR: 設定に失敗しました → " err))
       (progn
         (princ (strcat "\nPDFDIR: 図面フォルダ → " dir))
         (princ (strcat "\nPDFDIR: 設定後の値    → " (pdfdir:get))))))))

(defun pdfdir:cb (rx cmd)
  (if (member (strcase (car cmd)) *pdfdir-cmds*)
    (pdfdir:update)))

(defun c:PDFDIR ()
  (if (not *pdfdir-rx*)
    (setq *pdfdir-rx*
      (vlr-command-reactor nil '((:vlr-commandWillStart . pdfdir:cb)))))
  (princ "\nPDFDIR: 有効(PDF保存先を図面フォルダから開始します)")
  (pdfdir:update)
  (princ))

(defun c:PDFDIROFF ()
  (if *pdfdir-rx*
    (progn (vlr-remove *pdfdir-rx*) (setq *pdfdir-rx* nil)))
  (pdfdir:set "")
  (princ "\nPDFDIR: 無効(設定を空白に戻しました)")
  (princ))

(c:PDFDIR)
(princ)