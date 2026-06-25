;;; ============================================================
;;; SETCLR.LSP
;;; Commands to change object color in AutoCAD by typing a color code
;;; (ACI - AutoCAD Color Index). All-ASCII file to avoid any encoding
;;; issues when loading on different systems.
;;;
;;; Commands:
;;;   SETCLR   - change color of normally selected objects
;;;   SETCLRB  - change color of objects INSIDE a block, without
;;;              opening Block Editor (BEDIT). Works directly from
;;;              Model Space / Layout.
;;;
;;; How to load:
;;;   Type APPLOAD in AutoCAD, browse to this file, click Load.
;;;   Or drag-and-drop this .lsp file into the AutoCAD drawing area.
;;;
;;; Common ACI color codes:
;;;   0   = ByBlock
;;;   1   = Red
;;;   2   = Yellow
;;;   3   = Green
;;;   4   = Cyan
;;;   5   = Blue
;;;   6   = Magenta
;;;   7   = White/Black (depends on background)
;;;   8-249 = other ACI colors
;;;   256 = ByLayer
;;; ============================================================

;; ---------- helper: strip a DXF group code from an entity's data list ----------
(defun SETCLR:strip (key alist / result)
  (setq result nil)
  (foreach item alist
    (if (/= (car item) key)
      (setq result (cons item result))
    )
  )
  (reverse result)
)

;; ---------- helper: apply an ACI color code to one entity, removing any ----------
;; ---------- True Color (420) / Color Book (430) override that would    ----------
;; ---------- otherwise hide the change                                  ----------
(defun SETCLR:apply (ent colorcode / elist)
  (setq elist (entget ent))
  (setq elist (SETCLR:strip 420 elist))   ; remove True Color override
  (setq elist (SETCLR:strip 430 elist))   ; remove Color Book override
  (if (assoc 62 elist)
    (setq elist (subst (cons 62 colorcode) (assoc 62 elist) elist))
    (setq elist (append elist (list (cons 62 colorcode))))
  )
  (entmod elist)
  (entupd ent)
)

;; ---------- helper: apply color, drilling through nested blocks ----------
;; If the entity is a block reference (INSERT), this walks into the
;; block DEFINITION and recolors every entity inside it - and if any of
;; those are themselves block references, it recurses again. This means
;; SETCLR / SETCLRB now reach color no matter how many levels of nested
;; blocks are in between, automatically.
;;
;; CAUTION: this changes the BLOCK DEFINITION at every level. If a small
;; sub-block (e.g. a hinge or hardware symbol) is shared by several
;; different parent blocks, ALL of them will be recolored too, since
;; they all point to the same shared definition. This is normal AutoCAD
;; block behavior, not a bug.

(defun SETCLR:apply-deep (ent colorcode depth / etype)
  (if (<= depth 20)  ; safety limit against pathological nesting
    (progn
      (setq etype (cdr (assoc 0 (entget ent))))
      (if (= etype "INSERT")
        (SETCLR:recolor-block (cdr (assoc 2 (entget ent))) colorcode (1+ depth))
        (SETCLR:apply ent colorcode)
      )
    )
  )
)

(defun SETCLR:recolor-block (blockname colorcode depth / blk e)
  (setq blk (tblobjname "BLOCK" blockname))
  (if blk
    (progn
      (setq e (entnext blk))
      (while e
        (SETCLR:apply-deep e colorcode depth)
        (setq e (entnext e))
      )
    )
  )
)

;; ---------- SETCLR : change color of normally selected objects ----------
(defun c:SETCLR ( / ss i ent colorcode)

  (princ "\n>> Select objects to change color: ")
  (setq ss (ssget))

  (if ss
    (progn
      (setq colorcode nil)
      (while (not colorcode)
        (setq colorcode (getint "\n>> Enter color code (0=ByBlock, 1-255=ACI, 256=ByLayer): "))
        (cond
          ((null colorcode)
           (princ "\n>> You must type a number."))
          ((or (< colorcode 0) (> colorcode 256))
           (princ "\n>> Color code must be between 0 and 256.")
           (setq colorcode nil))
        )
      )

      (setq i 0)
      (repeat (sslength ss)
        (setq ent (ssname ss i))
        (SETCLR:apply-deep ent colorcode 0)
        (setq i (1+ i))
      )

      (princ
        (strcat "\n>> Changed color of " (itoa (sslength ss))
                " object(s) to color code " (itoa colorcode) ".")
      )
    )
    (princ "\n>> Nothing selected.")
  )
  (princ)
)


;; ---------- SETCLRB : change color of objects inside a block ----------
;; No clicking required to pick the block itself - this opens AutoCAD's
;; native "Edit Block Definition" dialog, where you choose the block
;; by NAME from a list (works for every block type: normal, dynamic,
;; anonymous, etc. - no pixel-precision click needed at all).
;; Then:
;;   1. Choose the block name in the dialog, click OK.
;;   2. Select objects inside using normal selection (click / window /
;;      crossing), with full visual highlight.
;;   3. Type the color code.
;;   4. The script automatically saves and closes Block Editor for you.
;;
;; IMPORTANT: this edits the BLOCK DEFINITION (same effect as manual BEDIT).
;; Every instance of that block in the drawing will change color too,
;; not just one instance.

(defun c:SETCLRB ( / ss i ent colorcode)

  (princ "\n>> Opening Block Editor - choose the block NAME from the list in the dialog, then click OK.")
  (command "_.BEDIT")

  (princ "\n>> Now select objects inside the block (click, or drag a window). Press Enter when done: ")
  (setq ss (ssget))

  (if ss
    (progn
      (setq colorcode nil)
      (while (not colorcode)
        (setq colorcode (getint "\n>> Enter color code (0=ByBlock, 1-255=ACI, 256=ByLayer): "))
        (cond
          ((null colorcode)
           (princ "\n>> You must type a number."))
          ((or (< colorcode 0) (> colorcode 256))
           (princ "\n>> Color code must be between 0 and 256.")
           (setq colorcode nil))
        )
      )

      (setq i 0)
      (repeat (sslength ss)
        (setq ent (ssname ss i))
        (SETCLR:apply-deep ent colorcode 0)
        (setq i (1+ i))
      )

      (princ
        (strcat "\n>> Changed color of " (itoa (sslength ss))
                " object(s) inside the block to color code "
                (itoa colorcode) ".")
      )
    )
    (princ "\n>> Nothing selected inside the block editor.")
  )

  (command "_.BSAVE")
  (command "_.BCLOSE")
  (command "_.REGENALL")
  (princ "\n>> Block editor saved and closed. Back to your drawing.")
  (princ)
)

(princ "\n[SETCLR] Loaded. Type SETCLR (normal objects) or SETCLRB (objects inside a block, no BEDIT needed).")
(princ)
