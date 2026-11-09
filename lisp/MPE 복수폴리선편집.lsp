;=====================================================
;  MPE 복수폴리선편집
;  만든이 김호영 (@hogiyo95)

;  여러 폴리선의 특성을 동시에 변경합니다.
;  (C) 닫기
;  (O) 열기
;  (S) 스플라인
;  (D) 비곡선화
;  (R) 반전
;  옵션의 초기값은 (C)로 설정하였습니다.

;  제작: 2024.11.25
;=====================================================

;-----------------------------------------------------
; MPE 명령어설정
;-----------------------------------------------------
(defun c:MPE (/ *error* cmd press i plss ent kind kw option pl pldat)
  (setq press (ssget "I"))
  (setq cmd (getvar 'CMDECHO))
  (setvar 'CMDECHO 0)
  (command "UNDO" "BE")

  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if plss
      (repeat (setq i (sslength plss))
        (vla-highlight (vlax-ename->vla-object (ssname plss (setq i (1- i)))) :vlax-false)
      )
    )
    (setvar 'CMDECHO 0)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (princ)
  )
  
  (if press
    (progn
      (setq i 0)
      (setq plss (ssadd))
      (repeat (sslength press)
        (setq ent (ssname press i))
        (setq kind (cdr (assoc 0 (entget ent))))
        (if (= kind "LWPOLYLINE")
          (ssadd ent plss)
        )
        (setq i (1+ i))
      )
    )
  )
  (if (not plss)
    (setq plss (ssget (list (cons 0 "LWPOLYLINE"))))
  )
  (repeat (setq i (sslength plss))
    (vla-highlight (vlax-ename->vla-object (ssname plss (setq i (1- i)))) :vlax-true)
  )
  (setq kw nil)
  (if (not oldMPE) (setq oldMPE "C"))
  (setq option (strcat "\n옵션을 골라주세요[닫기(C)/열기(O)/스플라인(S)/비곡선화(D)/반전(R)] <" oldMPE ">:"))
  (setq kw (strcase (getstring option)))
  (if (or (= kw "C") (= kw "O") (= kw "S") (= kw "D") (= kw "R"))
    (setq oldMPE kw)
    (setq kw oldMPE)
  )
  (cond
    ((= kw "C") 
     (progn
       (setq i 0)
       (repeat (sslength plss)
         (setq pl (ssname plss i))
         (setq pldat (entget pl))
         (if (= 0 (cdr (assoc 70 pldat)))
           (progn
             (setq pldat (subst (cons 70 1) (cons 70 0) pldat))
             (entmod pldat)
           )
         )
         (setq i (1+ i))
       )
    ))
    ((= kw "O") 
     (progn
       (setq i 0)
       (repeat (sslength plss)
         (setq pl (ssname plss i))
         (setq pldat (entget pl))
         (if (= 1 (cdr (assoc 70 pldat)))
           (progn
             (setq pldat (subst (cons 70 0) (cons 70 1) pldat))
             (entmod pldat)
           )
         )
         (setq i (1+ i))
       )
    ))
    ((= kw "S") 
     (progn
       (setq i 0)
       (repeat (sslength plss)
         (setq pl (ssname plss i))
         (command "_PEDIT" pl "S" "")
         (setq i (1+ i))
       )
    ))
    ((= kw "D") 
     (progn
       (setq i 0)
       (repeat (sslength plss)
         (setq pl (ssname plss i))
         (command "_PEDIT" pl "D" "")
         (setq i (1+ i))
       )
    ))
    ((= kw "R") 
     (progn
       (setq i 0)
       (repeat (sslength plss)
         (setq pl (ssname plss i))
         (command "_PEDIT" pl "R" "")
         (setq i (1+ i))
       )
    ))
  )
  
  (repeat (setq i (sslength plss))
    (vla-highlight (vlax-ename->vla-object (ssname plss (setq i (1- i)))) :vlax-false)
  )
  (setq plss nil)
  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)
  (princ "\n따라단! 복수폴리선편집 완료!")
  (princ)
); defun 종료
