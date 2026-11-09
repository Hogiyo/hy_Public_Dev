;=====================================================
;  HDR 해치각도돌리기
;  만든이 김호영 (@hogiyo95)

;  Hatch DiRection
;  해치패턴의 각도를 조절합니다.
;  기준선에서 돌아간 각도만큼
;  각각의 해치패턴 각도가 돌아갑니다.

;  제작: 2024.11.26
;=====================================================
;-----------------------------------------------------
; HDR 명령어설정
;-----------------------------------------------------
(defun c:HDR (/ *error* cmd HDRss ents i ent entdat pnt0 pnt1 pnt2 
              theta1 theta2 theta ent52)
  (princ "\n해치각도 돌리기 명령 접수!")
  (setq cmd (getvar 'CMDECHO))
  (setq ents (ssget))
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if HDRss
      (progn
        (setq i 0)
        (repeat (sslength HDRss)
          (redraw (ssname HDRss i) 4)
          (setq i (1+ i))
        )
      )
    )
    (setvar 'CMDECHO 0)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (princ)
  )
  (setvar 'CMDECHO 0)
  (command "UNDO" "BE")
  (setq i 0)
  (setq HDRss (ssadd))
  (repeat (sslength ents)
    (setq ent (ssname ents i))
    (setq entdat (entget ent))
    (if (and (= "HATCH" (cdr (assoc 0 entdat))) (assoc 52 entdat))
      (progn
        (ssadd ent HDRss)
        (redraw ent 3)
      )
    )
    (setq i (1+ i))
  )
  (if HDRss
    (progn
      (setq pnt0 (getpoint "\n해치각도변경의 기준점"))
      (setq pnt1 (getpoint pnt0 "\n현재각도 설정"))
      (setq pnt2 (getpoint pnt0 "\n바꿀각도 설정"))
      (setq theta1 (angle pnt0 pnt1))
      (setq theta2 (angle pnt0 pnt2))
      (setq theta (- theta2 theta1))
      (setq i 0)
      (repeat (sslength HDRss)
        (setq ent (ssname HDRss i))
        (setq entdat (entget ent))
        (setq ent52 (cdr (assoc 52 entdat)))
        (command "-HATCHEDIT" ent "" "P" "" "" (angtos (+ ent52 theta)))
        (setq i (1+ i))
      )
      (setq i 0)
      (repeat (sslength HDRss)
        (redraw (ssname HDRss i) 4)
        (setq i (1+ i))
      )
    )
  )
  (setq HDRss (cadr (sssetfirst nil HDRss)))
  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)
  (princ "\n빠밤! 해치각도 돌리기완료!")
  (princ)
); defun 종료
