;=====================================================
;  RR 참조회전시리즈
;  만든이 김호영 (@hogiyo95)

;  RR 참조회전 (Reference Rotate)
;  최소한의 선택을 기본옵션으로 하여 작업피로도를 줄였습니다.
;  기본값을 객체선택 > (기준점=첫째점)지정 
;  > 둘째점지정 > 변경점지정으로 두었고,
;  엔터(스페이스바)를 통해 참조옵션을 변경가능합니다.

;  RRC 복사참조회전 (Reference Rotate & Copy)
;  RR과 같은 옵션에 복사 기능을 추가하였습니다.
;  기본값을 객체선택 > (기준점=첫째점)지정 
;  > 둘째점지정 > 변경점지정으로 두었고,
;  엔터(스페이스바)를 통해 참조옵션을 변경가능합니다.

;  RH 참조각도를 0으로 (Rotate Horizontal)
;  객체를 선택하고 참조선분을 지정하면,
;  그 각도가 수평이 되게끔 회전합니다.

;  RV 참조각도를 90으로 (Rotate Vertical)
;  객체를 선택하고 참조선분을 지정하면,
;  그 각도가 수직이 되게끔 회전합니다.

;  RS 객체마다 제각기 회전
;  선택한 모든 객체가 각자의 기준점을 중심으로 회전합니다.
;  기준객체의 좌하단점에서 떨어진 위치를 기준점으로 삼습니다.
;  기준점 미선택시, 각자의 좌하단점을 기준점으로 합니다.

;  제작: 2024.03.04
;=====================================================
;-----------------------------------------------------
; RR 메인명령어설정
;-----------------------------------------------------
(defun c:RR (/ ent cmd *error* i p0 p1 p2 pr prr)
  (princ "\n참조회전할 객체를 선택해주세요")
  (setq ent (ssget))
  (setq cmd (getvar "CMDECHO"))
  (while (not ent)
    (princ "\n참조회전할 객체를 선택좀해주세요")
    (setq ent (ssget))
  )
  (setvar "CMDECHO" 0)
  (command "UNDO" "BE")
  (vl-load-com)

  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (repeat (setq i (sslength ent))
      (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-false)
    )
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ)
  )
  
  (repeat (setq i (sslength ent))
    (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-true)
  )
  (while (not p0) (setq p0 (getpoint "\n기준점을 지정해주세요: ")))
  (setq p1 (getpoint p0 "\n으디서(미선택시 참조기준점 변경): "))
  (if p1
    (progn
      (setq p2 (getpoint p0 "\n으디로(미선택시 변경참조기준점 변경): "))
      (if p2
        (command "_.ROTATE" ent "" p0 "R" p0 p1 p2)
        (progn
          (while (not prr) (setq prr (getpoint "\n변경참조기준점을 지정해주세요: ")))
          (while (not p2) (setq p2 (getpoint prr "\n변경참조끝점은?: ")))
          (command "_.ROTATE" ent "" p0 "R" p0 p1 "P" prr p2)
        )
      )
    )
    (progn
      (while (not pr) (setq pr (getpoint "\n참조기준점을 지정해주세요: ")))
      (while (not p1) (setq p1 (getpoint pr "\n으디서: ")))
      (setq p2 (getpoint pr "\n으디로(미선택시 변경참조기준점 변경): "))
      (if p2
        (command "_.ROTATE" ent "" p0 "R" pr p1 p2)
        (progn
          (while (not prr) (setq prr (getpoint "\n변경참조기준점을 지정해주세요: ")))
          (while (not p2) (setq p2 (getpoint prr "\n변경참조끝점은?: ")))
          (command "_.ROTATE" ent "" p0 "R" pr p1 "P" prr p2)
        )
      )
    )
  )
  (repeat (setq i (sslength ent))
    (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-false)
  )
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ "\n두둥탁! 참조회전완료")
  (princ)
); defun 종료
;-----------------------------------------------------
; RRC 메인명령어설정
;-----------------------------------------------------
(defun c:RRC (/ ent cmd *error* i p0 p1 p2 pr prr)
  (princ "\n복사 및 참조회전할 객체를 선택해주세요")
  (setq ent (ssget))
  (setq cmd (getvar "CMDECHO"))
  (while (not ent)
    (princ "\n복사 및 참조회전할 객체를 선택좀해주세요")
    (setq ent (ssget))
  )
  (setvar "CMDECHO" 0)
  (command "UNDO" "BE")
  (vl-load-com)

  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (repeat (setq i (sslength ent))
      (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-false)
    )
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ)
  )
  
  (repeat (setq i (sslength ent))
    (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-true)
  )
  (while (not p0) (setq p0 (getpoint "\n기준점을 지정해주세요: ")))
  (setq p1 (getpoint p0 "\n으디서(미선택시 참조기준점 변경): "))
  (if p1
    (progn
      (setq p2 (getpoint p0 "\n으디로(미선택시 변경참조기준점 변경): "))
      (if p2
        (command "_.ROTATE" ent "" p0 "C" "R" p0 p1 p2)
        (progn
          (while (not prr) (setq prr (getpoint "\n변경참조기준점을 지정해주세요: ")))
          (while (not p2) (setq p2 (getpoint prr "\n변경참조끝점은?: ")))
          (command "_.ROTATE" ent "" p0 "C" "R" p0 p1 "P" prr p2)
        )
      )
    )
    (progn
      (while (not pr) (setq pr (getpoint "\n참조기준점을 지정해주세요: ")))
      (while (not p1) (setq p1 (getpoint pr "\n으디서: ")))
      (setq p2 (getpoint pr "\n으디로(미선택시 변경참조기준점 변경): "))
      (if p2
        (command "_.ROTATE" ent "" p0 "C" "R" pr p1 p2)
        (progn
          (while (not prr) (setq prr (getpoint "\n변경참조기준점을 지정해주세요: ")))
          (while (not p2) (setq p2 (getpoint prr "\n변경참조끝점은?: ")))
          (command "_.ROTATE" ent "" p0 "C" "R" pr p1 "P" prr p2)
        )
      )
    )
  )
  (repeat (setq i (sslength ent))
    (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-false)
  )
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ "\n두둥탁! 복사 및 참조회전완료")
  (princ)
); defun 종료

;-----------------------------------------------------
; RH 메인명령어설정
;-----------------------------------------------------
(defun c:RH (/ ent cmd *error* i p0 p1 pr)
  (princ "\n참조회전할 객체를 선택해주세요")
  (setq ent (ssget))
  (setq cmd (getvar "CMDECHO"))
  (while (not ent)
    (princ "\n참조회전할 객체를 선택좀해주세요")
    (setq ent (ssget))
  )
  (setvar "CMDECHO" 0)
  (command "UNDO" "BE")
  (vl-load-com)

  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (repeat (setq i (sslength ent))
      (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-false)
    )
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ)
  )
  
  (repeat (setq i (sslength ent))
    (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-true)
  )
  (while (not p0) (setq p0 (getpoint "\n기준점을 지정해주세요: ")))
  (setq p1 (getpoint p0 "\n수평이 될 선분은? (미선택시 참조기준점 변경): "))
  (if p1
    (command "_.ROTATE" ent "" p0 "R" p0 p1 "0")
    (progn
      (while (not pr) (setq pr (getpoint "\n참조기준점을 지정해주세요: ")))
      (while (not p1) (setq p1 (getpoint pr "\n수평이 될 참조선분지정: ")))
      (command "_.ROTATE" ent "" p0 "R" pr p1 "0")
    )
  )
  (repeat (setq i (sslength ent))
    (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-false)
  )
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ "\n두둥탁! 참조선분을 수평에 맞춰 회전완료")
  (princ)
); defun 종료

;-----------------------------------------------------
; RV 메인명령어설정
;-----------------------------------------------------
(defun c:RV (/ ent cmd *error* i p0 p1 pr)
  (princ "\n참조회전할 객체를 선택해주세요")
  (setq ent (ssget))
  (setq cmd (getvar "CMDECHO"))
  (while (not ent)
    (princ "\n참조회전할 객체를 선택좀해주세요")
    (setq ent (ssget))
  )
  (setvar "CMDECHO" 0)
  (command "UNDO" "BE")
  (vl-load-com)

  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (repeat (setq i (sslength ent))
      (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-false)
    )
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ)
  )
  
  (repeat (setq i (sslength ent))
    (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-true)
  )
  (while (not p0) (setq p0 (getpoint "\n기준점을 지정해주세요: ")))
  (setq p1 (getpoint p0 "\n수직이 될 선분은? (미선택시 참조기준점 변경)"))
  (if p1
    (command "_.ROTATE" ent "" p0 "R" p0 p1 "90")
    (progn
      (while (not pr) (setq pr (getpoint "\n참조기준점을 지정해주세요: ")))
      (while (not p1) (setq p1 (getpoint pr "\n수직이 될 참조선분지정: ")))
      (command "_.ROTATE" ent "" p0 "R" pr p1 "90")
    )
  )
  (repeat (setq i (sslength ent))
    (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-false)
  )
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ "\n두둥탁! 참조선분을 수직에 맞춰 회전완료")
  (princ)
); defun 종료

;-----------------------------------------------------
; RS 메인명령어설정
;-----------------------------------------------------
(defun c:RS (/ ss cmd adr uxd uang wcs uch *error* i p0 p1 p2 theta ptld ptru vec0 stent ent)
  (princ "\n제각기 90도 또는 180도 회전할 객체들을 선택해주세요")
  (setq ss (ssget))
  (setq cmd (getvar "CMDECHO"))
  (setq adr (getvar "ANGDIR"))
  (setq uxd (getvar "UCSXDIR"))
  (setq uang (angle (list 0 0) (list (car uxd) (cadr uxd))))
  (setq wcs (getvar "WORLDUCS"))
  (setq uch nil)
  (while (not ss)
    (princ "\n제각기 90도 또는 180도 회전할 객체들을 선택좀해주세요")
    (setq ss (ssget))
  )
  (setvar "CMDECHO" 0)
  (command "UNDO" "BE")
  (vl-load-com)

  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (repeat (setq i (sslength ss))
      (vla-highlight (vlax-ename->vla-object (ssname ss (setq i (1- i)))) :vlax-false)
    )
    (if uch (command-s "_UCS" "P"))
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ)
  )
  
  (repeat (setq i (sslength ss))
    (vla-highlight (vlax-ename->vla-object (ssname ss (setq i (1- i)))) :vlax-true)
  )

  (setq stent (car (entsel "\n기준객체 선택:"))) 
  (if stent
    (progn
      (if (zerop wcs)
        (progn
          (command "_UCS" "W")
          (setq uch T)
          (command "_ROTATE" stent "" (list 0 0) (angtos (- uang)))
          (vla-GetBoundingBox (vlax-ename->vla-object stent) 'ptld 'ptru)
          (setq ptld (vlax-safearray->list ptld))
          (setq ptld (list (- (* (car ptld) (cos uang)) (* (cadr ptld) (sin uang))) 
                           (+ (* (car ptld) (sin uang)) (* (cadr ptld) (cos uang)))
                     )
          )
          (command "_ROTATE" stent "" (list 0 0) (angtos uang))
          (command "_UCS" "P")
          (setq uch nil)
          (setq ptld (trans ptld 0 1))
        )
        (progn
          (vla-GetBoundingBox (vlax-ename->vla-object stent) 'ptld 'ptru)
          (setq ptld (vlax-safearray->list ptld))
        )
      )
      (setq p0 (getpoint "\n기준점을 지정해주세요(미지정시 좌하단점): "))
      (if (not p0)
        (setq vec0 (list 0 0))
        (setq vec0 (list (- (car p0) (car ptld)) (- (cadr p0) (cadr ptld))))
      )
    )
    (setq vec0 (list 0 0))
  )
  
  (setq p0 (getpoint "\n각도설정의 기준점"))
  (setq p1 (getpoint p0 "\n으디서"))
  (setq p2 (getpoint p0 "\n으디로"))
  (setq theta (- (angle p0 p2) (angle p0 p1)))

  (setq i 0)
  (repeat (sslength ss)
    (setq ent (ssname ss i))
    (if (zerop wcs)
      (progn
        (command "_UCS" "W")
        (setq uch T)
        (command "_ROTATE" ent "" (list 0 0) (angtos (- uang)))
        (vla-GetBoundingBox (vlax-ename->vla-object ent) 'ptld 'ptru)
        (setq ptld (vlax-safearray->list ptld))
        (setq ptld (list (- (* (car ptld) (cos uang)) (* (cadr ptld) (sin uang))) 
                         (+ (* (car ptld) (sin uang)) (* (cadr ptld) (cos uang)))
                   )
        )
        (command "_ROTATE" ent "" (list 0 0) (angtos uang))
        (command "_UCS" "P")
        (setq uch nil)
        (setq ptld (trans ptld 0 1))
      )
      (progn
        (vla-GetBoundingBox (vlax-ename->vla-object ent) 'ptld 'ptru)
        (setq ptld (vlax-safearray->list ptld))
      )
    )
    (setq p0 (list (+ (car ptld) (car vec0)) (+ (cadr ptld) (cadr vec0))))
    (if (= adr 0) 
      (command "_.ROTATE" ent "" p0 (angtos theta))
      (command "_.ROTATE" ent "" p0 (angtos (+ theta pi)))
    )
    (setq i (1+ i))
  )

  (repeat (setq i (sslength ss))
    (vla-highlight (vlax-ename->vla-object (ssname ss (setq i (1- i)))) :vlax-false)
  )
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ "\n두둥탁! 제각기 회전완료")
  (princ)
); defun 종료
