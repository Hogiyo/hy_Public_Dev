;=====================================================
;  KT 두께삭제
;  만든이 김호영 (@hogiyo95)

;  Kill Thickness
;  선택한 객체의 두께값을 없앱니다.
;  선가중치, 전역폭과는 다른 개념입니다.

;  제작: 2024.04.22
;=====================================================

(defun c:KT (/ cmd *error* ents ent entlen entdat 
             now39 KTss i)
  (setq cmd (getvar 'CMDECHO))
  (setvar 'CMDECHO 0)
  (princ "\n두께를 삭제할 객체를 선택해주세요") 
  (setq ents (ssget))
  (command "UNDO" "BE")
  
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if KTss
      (repeat (setq i (sslength KTss))
        (vla-highlight (vlax-ename->vla-object (ssname KTss (setq i (1- i)))) :vlax-false)
      )
    )
    (setvar 'CMDECHO 0)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (princ)
  )
  
  
  (setq entlen (sslength ents))
  
  (setq KTss (ssadd))
  (setq i 0)
  (repeat entlen
    (setq ent (ssname ents i))
    (setq entdat (entget ent))
    (if (assoc 39 entdat)
      (progn
        (vla-highlight (vlax-ename->vla-object ent) :vlax-true)
        (ssadd ent KTss)
        (setq now39 (assoc 39 entdat))
        (setq entdat (subst (cons 39 0) now39 entdat))
        (entmod entdat)
      )
    )
    (setq i (1+ i))
  )
  (repeat (setq i (sslength KTss))
    (vla-highlight (vlax-ename->vla-object (ssname KTss (setq i (1- i)))) :vlax-false)
  )
  (setq KTss nil)
  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)
  (princ "\n두둥탁! 선택한 객체의 두께를 없앴습니다")
  (princ)
);defun 종료