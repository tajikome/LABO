;; PDFDIR - 2026-11-21 / Windows AutoCAD 2026
;; Start the PDF / plot-to-file "save as" dialog in the folder of the current drawing.
;; Writes only the PLOTTOFILEPATH setting (Options > Plot and Publish > Plot to file).
;; No file or drawing data is deleted, moved, edited or optimized.
;; Unsaved drawings (no folder yet) are skipped and the existing setting is kept.
(vl-load-com)

;; Commands that open the PDF / plot-to-file save dialog.
(setq pdfdir:cmds '("PLOT" "-PLOT" "EXPORTPDF"))

;; Folder of the current drawing without a trailing separator, or nil.
(defun pdfdir:folder ( / p n)
  (if (= 1 (getvar "DWGTITLED"))
    (progn
      (setq p (getvar "DWGPREFIX")
            n (strlen p))
      (if (and (> n 3) (member (substr p n 1) '("\\" "/")))
        (setq p (substr p 1 (1- n))))
      (if (vl-file-directory-p p) p))))

;; Point PLOTTOFILEPATH at the current drawing's folder. Returns the folder or nil.
(defun pdfdir:apply ( / dir res)
  (setq dir (pdfdir:folder))
  (if dir
    (progn
      (if (/= (strcase (getvar "PLOTTOFILEPATH")) (strcase dir))
        (progn
          (setq res (vl-catch-all-apply 'setvar (list "PLOTTOFILEPATH" dir)))
          (if (vl-catch-all-error-p res)
            (princ (strcat "\nPDFDIR: could not set the folder: "
                           (vl-catch-all-error-message res))))))
      dir)))

;; Runs just before PLOT / EXPORTPDF. Never lets an error reach the command.
(defun pdfdir:on-command (rx info)
  (if (member (strcase (car info)) pdfdir:cmds)
    (vl-catch-all-apply 'pdfdir:apply nil))
  (princ))

(defun pdfdir:off ()
  (if pdfdir:rx
    (progn
      (vl-catch-all-apply 'vlr-remove (list pdfdir:rx))
      (setq pdfdir:rx nil))))

;; Reload-safe: drop our own old reactor first, then register again.
(pdfdir:off)
(setq pdfdir:rx
  (vlr-command-reactor "PDFDIR" '((:vlr-commandWillStart . pdfdir:on-command))))

;; PDFDIR    : apply now and show the current plot-to-file folder.
(defun c:PDFDIR ()
  (pdfdir:apply)
  (princ (strcat "\nPDFDIR: plot-to-file folder = " (getvar "PLOTTOFILEPATH")))
  (princ))

;; PDFDIROFF : stop following the drawing folder (the folder set last stays as is).
(defun c:PDFDIROFF ()
  (pdfdir:off)
  (princ "\nPDFDIR: off. Set the folder in OPTIONS > Plot and Publish if needed.")
  (princ))

(princ "\nPDFDIR loaded: PDF output dialog starts in the drawing folder. (PDFDIROFF to stop)")
(princ)
