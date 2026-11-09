;=====================================================
;  F0 반지름0필렛(필렛값복구)
;  만든이 김호영 (@hogiyo95)

;  반지름을 0으로 하는 필렛을 수행한 후
;  필렛값을 원상복구합니다.

;  제작: 2024.06.24
;=====================================================
(defun c:F0 (/ cmd frad *error*)
  (setq cmd (getvar 'CMDECHO))
  (setq frad (getvar 'FILLETRAD))
  (setvar 'CMDECHO 0)
  (command "UNDO" "BE")
  (setvar 'FILLETRAD 0)
  
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar 'FILLETRAD frad)
    (setvar 'CMDECHO 0)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (princ)
  )
  (command "FILLET" pause pause)
  
  (setvar 'FILLETRAD frad)
  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)
  (princ "\n반지름을 0으로하는 필렛완료")
  (princ)
);defun 종료