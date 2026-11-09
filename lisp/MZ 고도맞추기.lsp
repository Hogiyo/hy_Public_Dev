;=====================================================
;  MZ 고도맞추기
;  만든이 김호영 (@hogiyo95)

;  Match Z value
;  선택한 객체의 고도값에 맞춥니다.
;  고도 맞추기의 대상은 폴리라인 또는 라인입니다.

;  제작: 2024.02.02
;=====================================================

(defun c:MZ (/ cmd *error* refss refdat refent ref38 ents 
             ent entlen entdat kind now38 now10 now11 TGss i)
  (setq cmd (getvar 'CMDECHO))
  (setvar 'CMDECHO 0)
  (if (setq refss (ssget "_I"))
    (setq refent (ssname refss 0))
    (setq refent (car (entsel "\n고도의 기준이 될 폴리라인을 선택해주세요")))
  )
  (while (not refent)
    (setq refent (car (entsel "\n고도의 기준이 될 폴리라인을 선택좀 해주세요")))
  )
  (command "UNDO" "BE")
  
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (redraw refent 4)
    (if TGss
      (repeat (setq i (sslength TGss))
        (vla-highlight (vlax-ename->vla-object (ssname TGss (setq i (1- i)))) :vlax-false)
      )
    )
    (setvar 'CMDECHO 0)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (princ)
  )
  
  (redraw refent 3)
  (setq refdat (entget refent))
  (setq kind (cdr (assoc 0 refdat)))
  (if (= kind "LWPOLYLINE")
    (progn
      (setq ref38 (assoc 38 refdat))
      (if (not ref38)
        (progn
          (princ "\n해당객체는 고도값이 없어서 0으로 간주합니다.")
          (setq ref38 (cons 38 0))
        )
      )
    )
    (progn
      (setq ref38 (assoc 38 refdat))
      (if (not ref38)
        (progn
          (princ "\n해당객체는 폴리라인도 아니고, 고도값이 없습니다.")
          (exit)
        )
      )
    )
  )
  (princ "\n어떤 녀석들을 '그 고도'에 맞춰드릴까요?")
  (setq ents (ssget))
  (setq entlen (sslength ents))
  
  (setq TGss (ssadd))
  (setq i 0)
  (repeat entlen
    (setq ent (ssname ents i))
    (setq entdat (entget ent))
    (setq kind (cdr (assoc 0 entdat)))
    (if (= kind "LWPOLYLINE")
      (progn
        (vla-highlight (vlax-ename->vla-object ent) :vlax-true)
        (ssadd ent TGss)
        (setq now38 (assoc 38 entdat))
        (setq entdat (subst ref38 now38 entdat))
        (entmod entdat)
      )
      (if (= kind "LINE")
        (progn
          (vla-highlight (vlax-ename->vla-object ent) :vlax-true)
          (ssadd ent TGss)
          (setq now10 (assoc 10 entdat))
          (setq now11 (assoc 11 entdat))
          (setq entdat (subst (cons 10 (list (car (cdr now10)) (cadr (cdr now10)) (cdr ref38))) now10 entdat))
          (setq entdat (subst (cons 11 (list (car (cdr now11)) (cadr (cdr now11)) (cdr ref38))) now11 entdat))
          (entmod entdat)
        )
      )
    )
    (setq i (1+ i))
  )
  (repeat (setq i (sslength TGss))
    (vla-highlight (vlax-ename->vla-object (ssname TGss (setq i (1- i)))) :vlax-false)
  )
  (setq TGss nil)
  (redraw refent 4)
  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)
  (princ "\n두둥탁! 고도를 맞추어드렸습니다!")
  (princ)
);defun 종료