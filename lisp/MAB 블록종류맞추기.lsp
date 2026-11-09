;=====================================================
;  MAB 블록종류맞추기
;  만든이 김호영 (@hogiyo95)

;  MAtch Block
;  바꿀 객체를 선택합니다
;  교체의 기준이 될 블록 선택합니다.
;  제자리에서 블록기준점에 맞추어
;  블록이 교체됩니다.

;  제작: 2024.12.06
;=====================================================

;-----------------------------------------------------
; MAB 명령어설정
;-----------------------------------------------------
(defun c:MAB (/ *error* ents entlen cmd blk
              MABss i ent entdat kind now02 new02)
  (setq ents (ssget))
  (setq entlen (sslength ents))
  (setq cmd (getvar 'CMDECHO))
  (setvar 'CMDECHO 0)
  (command "UNDO" "BE")
  
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if MABss
      (repeat (setq i (sslength MABss))
        (redraw (ssname MABss (setq i (1- i))) 4)
      )
    )
    (setvar 'CMDECHO 0)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (princ)
  )
  
  (setq MABss (ssadd))
  (setq i 0)
  (repeat entlen
    (setq ent (ssname ents i))
    (setq entdat (entget ent))
    (setq kind (cdr (assoc 0 entdat)))
    (if (= kind "INSERT")
      (progn
        (redraw ent 3)
        ;(vla-highlight (vlax-ename->vla-object ent) :vlax-true)
        (ssadd ent MABss)
      ); progn 종료
    ); if 종료
    (setq i (1+ i))
  ); repeat 종료
  
  (setq blk (car (entsel "\n어떤블록으로 교체해드릴까요?: ")))
  (setq new02 (cdr (assoc 2 (entget blk))))
  
  (setq i 0)
  (repeat (sslength MABss)
    (setq ent (ssname MABss i))
    (redraw ent 4)
    (setq entdat (entget ent))
    (setq now02 (cdr (assoc 2 entdat)))
    (setq entdat (subst (cons 2 new02) (cons 2 now02) entdat))
    (entmod entdat)
    (setq i (1+ i))
  ); repeat 종료
  ;(repeat (setq i (sslength MABss))
  ;  (vla-highlight (vlax-ename->vla-object (ssname MABss (setq i (1- i)))) :vlax-false)
  ;)
  (setq MABss (cadr (sssetfirst nil MABss)))
  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)
  (princ "\n따라단! 제자리에서 블록교체 완료!")
  (princ)
); defun 종료