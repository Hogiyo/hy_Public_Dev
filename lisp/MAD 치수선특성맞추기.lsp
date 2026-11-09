;=====================================================
;  MAD 치수선특성맞추기
;  만든이 김호영 (@hogiyo95)

;  MAtch Dim
;  선택한 객체중 치수선만 선별하여
;  참조객체의 특성으로 맞춥니다.

;  제작: 2024.02.29
;=====================================================

(defun c:MAD (/ cmd refss refent ents ent entlen entdat kind Dimss i)
  (setq cmd (getvar 'CMDECHO))
  (setvar 'CMDECHO 0)
  (if (setq refss (ssget "_I"))
    (setq refent (ssname refss 0))
    (setq refent (car (entsel "\n특성의 기준이 될 객체를 선택해주세요")))
  )
  (command "UNDO" "BE")
  
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (redraw refent 4)
    (if Dimss
      (repeat (setq i (sslength Dimss))
        (vla-highlight (vlax-ename->vla-object (ssname Dimss (setq i (1- i)))) :vlax-false)
      )
    )
    (setvar 'CMDECHO 0)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (princ)
  )
  
  
  (while (not refent)
    (setq refent (car (entsel "\n특성의 기준이 될 객체를 선택좀 해주세요")))
  )
  (redraw refent 3)
  (setq refdat (entget refent '("ACAD")))
  (if (not refdat) (setq refdat (entget refent)))

  (princ "\n어떤 녀석들을 '그 특성'에 맞춰드릴까요?")
  (setq ents (ssget))
  (setq entlen (sslength ents))
  
  (setq Dimss (ssadd))
  (setq i 0)
  (repeat entlen
    (setq ent (ssname ents i))
    (setq entdat (entget ent))
    (setq kind (cdr (assoc 0 entdat)))
    (if (= kind "DIMENSION")
      (progn
        (vla-highlight (vlax-ename->vla-object ent) :vlax-true)
        (ssadd ent Dimss)
      )
      (if (vl-string-search "_DIMENSION" kind)
        (progn
          (vla-highlight (vlax-ename->vla-object ent) :vlax-true)
          (ssadd ent Dimss)
        )
      )
    )
    (setq i (1+ i))
  )
  (repeat (setq i (sslength Dimss))
    (vla-highlight (vlax-ename->vla-object (ssname Dimss (setq i (1- i)))) :vlax-false)
  )
  (command "_MATCHPROP" refent Dimss "")
  (setq Dimss nil)
  (redraw refent 4)
  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)
  (princ "\n두둥탁! 치수선의 특성을 맞추어드렸습니다!")
  (princ)
);defun 종료