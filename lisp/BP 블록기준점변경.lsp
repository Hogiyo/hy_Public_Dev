;=====================================================
;  BP 블록기준점변경
;  만든이 김호영 (@hogiyo95)

;  Block Point
;  블록객체의 기준점을 변경합니다.
;  블록내부의 변화가 생기지 않습니다.
;  Lee Mac의 Change Block Base Point를
;  토대로 제작하였습니다.

;  제작: 2024.12.13
;=====================================================

; 함수 mxv Matrix x Vector  -  Vladimir Nesterovsky
(defun mxv ( m v )
    (mapcar '(lambda ( r ) (apply '+ (mapcar '* r v))) m)
)
;-----------------------------------------------------
; 함수 mxm Matrix x Matrix  -  Vladimir Nesterovsky
(defun mxm ( m n )
    ((lambda ( a ) (mapcar '(lambda ( r ) (mxv a r)) m)) (trp n))
)
;-----------------------------------------------------
; 함수 mxm Matrix x Matrix  -  Doug Wilson
(defun trp ( m )
    (apply 'mapcar (cons 'list m))
)
;-----------------------------------------------------
; 함수 LM:blockname  -  Lee Mac
(defun LM:blockname ( obj )
    (if (vlax-property-available-p obj 'effectivename)
        (defun LM:blockname ( obj ) (vla-get-effectivename obj))
        (defun LM:blockname ( obj ) (vla-get-name obj))
    )
    (LM:blockname obj)
)
;-----------------------------------------------------
; 함수 refgeom  -  Lee Mac
(defun refgeom ( ent / ang enx mat ocs )
    (setq enx (entget ent)
          ang (cdr (assoc 050 enx))
          ocs (cdr (assoc 210 enx))
    )
    (list
        (setq mat
            (mxm
                (mapcar '(lambda ( v ) (trans v 0 ocs t))
                   '(
                        (1.0 0.0 0.0)
                        (0.0 1.0 0.0)
                        (0.0 0.0 1.0)
                    )
                )
                (mxm
                    (list
                        (list (cos ang) (- (sin ang)) 0.0)
                        (list (sin ang) (cos ang)     0.0)
                       '(0.0 0.0 1.0)
                    )
                    (list
                        (list (cdr (assoc 41 enx)) 0.0 0.0)
                        (list 0.0 (cdr (assoc 42 enx)) 0.0)
                        (list 0.0 0.0 (cdr (assoc 43 enx)))
                    )
                )
            )
        )
        (mapcar '- (trans (cdr (assoc 10 enx)) ocs 0)
            (mxv mat (cdr (assoc 10 (tblsearch "block" (cdr (assoc 2 enx))))))
        )
    )
)
;-----------------------------------------------------
; 함수 revrefgeom  -  Lee Mac
(defun revrefgeom ( ent / ang enx mat ocs )
    (setq enx (entget ent)
          ang (cdr (assoc 050 enx))
          ocs (cdr (assoc 210 enx))
    )
    (list
        (setq mat
            (mxm
                (list
                    (list (/ 1.0 (cdr (assoc 41 enx))) 0.0 0.0)
                    (list 0.0 (/ 1.0 (cdr (assoc 42 enx))) 0.0)
                    (list 0.0 0.0 (/ 1.0 (cdr (assoc 43 enx))))
                )
                (mxm
                    (list
                        (list (cos ang)     (sin ang) 0.0)
                        (list (- (sin ang)) (cos ang) 0.0)
                       '(0.0 0.0 1.0)
                    )
                    (mapcar '(lambda ( v ) (trans v ocs 0 t))
                        '(
                             (1.0 0.0 0.0)
                             (0.0 1.0 0.0)
                             (0.0 0.0 1.0)
                         )
                    )
                )
            )
        )
        (mapcar '- (cdr (assoc 10 (tblsearch "block" (cdr (assoc 2 enx)))))
            (mxv mat (trans (cdr (assoc 10 enx)) ocs 0))
        )
    )
)
;-----------------------------------------------------
; 함수 LM:acdoc  -  Lee Mac
(defun LM:acdoc nil
    (eval (list 'defun 'LM:acdoc 'nil (vla-get-activedocument (vlax-get-acad-object))))
    (LM:acdoc)
)

;-----------------------------------------------------
; BP 명령어설정
;-----------------------------------------------------
(defun c:BP (/ *error* cmd blk blkdat new10 now10 mat vec bln 
             lockedlaylst vlaLAY chkLAY LAYnm totvlablk)
  (setq cmd (getvar "CMDECHO"))
  
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setq vlaLAY (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))))
    (if lockedlaylst
      (foreach yoso lockedlaylst
        (vla-put-lock (vla-item vlaLAY yoso) :vlax-true)
      )
    )
    (if blk
      (redraw blk 4)
    )
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ)
  )
  
  (setvar "CMDECHO" 0)
  (command "UNDO" "BE")
  
  (setq blk nil)
  (while (not blk)
    (setq blk (car (entsel "\n기준점을 변경할 블록 선택")))
    (setq blkdat (entget blk))
    (if (/= "INSERT" (cdr (assoc 0 blkdat)))
      (progn
        (setq blk nil)
        (princ "\n선택한 객체는 블록이 아닙니다.")
      )
    )
  )
  (redraw blk 3)
  (setq new10 nil)
  (while (not new10)
    (setq new10 (getpoint "\n새로운 기준점 지정"))
  )
  (setq now10 (cdr (assoc 10 blkdat)))
  (setq mat (car (revrefgeom blk)))
  (setq vec (mxv mat (mapcar '- (trans new10 1 0) (trans now10 blk 0))))
  (setq bln (LM:blockname (vlax-ename->vla-object blk)))
  (setq lockedlaylst nil)
  (setq vlaLAY (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))))
  (setq chkLAY (tblnext "LAYER" T))
  (while chkLAY
    (setq LAYnm (cdr (assoc 2 chkLAY)))
    (if (= (vla-get-lock (vla-item vlaLAY LAYnm)) :vlax-true)
      (progn
        (setq lockedlaylst (cons LAYnm lockedlaylst))
        (vla-put-lock (vla-item vlaLAY LAYnm) :vlax-false)
      )
    )
    (setq chkLAY (tblnext "LAYER")) 
  )
  (vlax-for obj (vla-item (vla-get-blocks (LM:acdoc)) bln)
    (vlax-invoke obj 'move vec '(0.0 0.0 0.0))
  )
  (setq totvlablk (vla-get-blocks (LM:acdoc)))
  (vlax-for vlablk totvlablk
    (if (= :vlax-false (vla-get-isxref vlablk))
      (vlax-for obj vlablk
        (if
          (and
              (= "AcDbBlockReference" (vla-get-objectname obj))
              (= bln (LM:blockname obj))
              (vlax-write-enabled-p obj)
          )
          (vlax-invoke obj 'move '(0.0 0.0 0.0) (mxv (car (refgeom (vlax-vla-object->ename obj))) vec))
        )
      )
    )
  )
  (if (= 1 (cdr (assoc 66 blkdat)))
    (command "_.ATTSYNC" "_N" bln)
  )
  (setq vlaLAY (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))))
  (if lockedlaylst
    (foreach yoso lockedlaylst
      (vla-put-lock (vla-item vlaLAY yoso) :vlax-true)
    )
  )
  
  (setq lockedlaylst nil)
  (redraw blk 4)
  (setq totvlablk (vla-get-blocks (LM:acdoc)))
  (vlax-for vlablk totvlablk
    (if (= bln (LM:blockname vlablk))
      (vlax-for obj vlablk
        (if (= "AcDbBlockReference" (vla-get-objectname obj))
          (vla-update obj)
        )
      )
    )
  )
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ "\n빠밤! 블록 기준점변경완료!")
  (princ)
); defun 종료
