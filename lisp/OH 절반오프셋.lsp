;=====================================================
;  OH 절반오프셋
;  만든이 김호영 (@hogiyo95)

;  Offset Half
;  기존의 오프셋값을 확인하여 그 절반만큼 오프셋합니다.
;  캐드의 "OFFSET"과 병행으로 사용가능합니다.

;  제작: 2023.11.29
;=====================================================
(defun c:OH (/ *error* od hod)
  (setq od (getvar 'OFFSETDIST))
  
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar 'OFFSETDIST od)
    (princ)
  )

  (if (> od 0)
    (princ "\n원본거리확보완료")
    (setq od (getreal "\n원본거리를 설정해주세요"))
  )
  (setq hod (/ od 2))
  (command "offset" hod pause pause "")
  (setvar 'OFFSETDIST od)
  (princ)
)