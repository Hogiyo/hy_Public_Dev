;=====================================================
;  L0 레이어0으로변경
;  만든이 김호영 (@hogiyo95)

;  객체를 선택하고 "L0"을 입력하면
;  해당 객체의 레이어를 "0"으로 변경하고,
;  객체선택 없이 "L0"을 입력하면
;  현재레이어를 "0"으로 변경합니다.

;  제작: 2024.06.24
;=====================================================
(defun c:L0 (/ cmd clay *error* ss i ent entdat entlay)
  (setq cmd (getvar 'CMDECHO))
  (setq clay (getvar 'CLAYER))
  (setvar 'CMDECHO 0)
  (setq ss (ssget "_I"))
  (command "UNDO" "BE")
  
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if (not ss) (setvar 'CLAYER clay))
    (setvar 'CMDECHO 0)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (princ)
  )
  
  (if ss
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq ent (ssname ss i))
        (setq entdat (entget ent))
        (setq entlay (cdr (assoc 8 entdat)))
        (setq entdat (subst (cons 8 "0") (cons 8 entlay) entdat))
        (entmod entdat)
        (setq i (1+ i))
      )
    )
    (setvar 'CLAYER "0")
  )
  
  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)
  (if ss
    (princ (strcat "\n선택한 객체 " (itoa (sslength ss)) "개를 레이어 0으로 옮겼어요."))
    (princ "\n선택된 객체가 없어서 현재레이어를 0으로 바꿨어요.")
  )
  (princ)
);defun 종료