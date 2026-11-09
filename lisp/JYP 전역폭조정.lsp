;=====================================================
;  JYP 전역폭 조정
;  만든이 김호영 (@hogiyo95)

;  선택한 폴리라인의 전역폭을 조정합니다.

;  제작: 2024.02.02
;=====================================================
(defun c:JYP (/ cmd TGss i oldJYP ents ent kind
             TGlen new43 entdat now43)
  (princ "\n전역폭을 조정할 객체를 선택해주세요")
  (setq ents (ssget))
  (setq cmd (getvar 'CMDECHO))
  (setvar 'CMDECHO 0)
  (command "UNDO" "BE")
  (setvar 'CMDECHO cmd)
  
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if TGss
      (repeat (setq i TGlen)
        (vla-highlight (vlax-ename->vla-object (ssname TGss (setq i (1- i)))) :vlax-false)
      )
    )
    (setvar 'CMDECHO 0)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (princ)
  )
  
  (setq TGss (ssadd))
  (setq i 0)
  (repeat (sslength ents)
    (setq ent (ssname ents i))
    (setq kind (cdr (assoc 0 (entget ent))))
    (if (= kind "LWPOLYLINE")
      (progn
        (vla-highlight (vlax-ename->vla-object ent) :vlax-true)
        (ssadd ent TGss)
      )
    )
    (setq i (1+ i))
  )
  (setq TGlen (sslength TGss))
  (if (< TGlen 1)
    (progn
      (princ "\n삐빅! 선택된 폴리라인객체가 없습니다.")
      (exit)
    )
  )
  
  (if JYPnum
    (setq oldJYP JYPnum);JYPnum은 전역변수
    (setq oldJYP 0.0)
  )
  (setq JYPnum (getreal (strcat "\n원하는 전역폭을 입력해주세요 <"(rtos oldJYP 2 1)">: ")))
  (if (not JYPnum) (setq JYPnum oldJYP))

  (setq new43 (cons 43 JYPnum))
  
  (setq i 0)
  (repeat TGlen
    (setq ent (ssname TGss i))
    (setq entdat (entget ent))
    (setq now43 (assoc 43 entdat))
    (if now43 
      (setq entdat (subst new43 now43 entdat))
      (setq entdat (append entdat (list new43)))
    )
    (entmod entdat)
    (vla-highlight (vlax-ename->vla-object ent) :vlax-false)
    (setq i (1+ i))
  )
  (setq TGss nil)
  (setvar 'CMDECHO 0)
  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)
  (princ "\n두둥탁! 전역폭 조정완료!")
  (princ)
);defun 종료