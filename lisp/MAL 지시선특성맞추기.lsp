;=====================================================
;  MAL 지시선특성맞추기
;  만든이 김호영 (@hogiyo95)

;  MAtch Lead
;  선택한 객체중 지시선만 선별하여
;  참조객체의 특성으로 맞춥니다.

;  제작: 2024.04.22
;=====================================================

(defun c:MAL (/ cmd refss refent ents ent entlen entdat kind Leadss i)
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
    (if Leadss
      (repeat (setq i (sslength Leadss))
        (vla-highlight (vlax-ename->vla-object (ssname Leadss (setq i (1- i)))) :vlax-false)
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
  (setq refdat (entget refent))

  (princ "\n어떤 녀석들을 '그 특성'에 맞춰드릴까요?")
  (setq ents (ssget))
  (setq entlen (sslength ents))
  
  (setq Leadss (ssadd))
  (setq i 0)
  (repeat entlen
    (setq ent (ssname ents i))
    (setq entdat (entget ent))
    (setq kind (cdr (assoc 0 entdat)))
    (if (or (= kind "LEADER") (= kind "MULTILEADER"))
      (progn
        (vla-highlight (vlax-ename->vla-object ent) :vlax-true)
        (ssadd ent Leadss)
      )
    )
    (setq i (1+ i))
  )
  (repeat (setq i (sslength Leadss))
    (vla-highlight (vlax-ename->vla-object (ssname Leadss (setq i (1- i)))) :vlax-false)
  )
  (command "_MATCHPROP" refent Leadss "")
  (setq Leadss nil)
  (redraw refent 4)
  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)
  (princ "\n두둥탁! 치수선의 특성을 맞추어드렸습니다!")
  (princ)
);defun 종료