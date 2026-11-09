;=====================================================
;  BYLBYB 객체특성맞추기
;  만든이 김호영 (@hogiyo95)

;  BYL 바이레이어로 객체특성맞추기(BY Layer)
;    (A) 모두
;    (C) 색상
;    (T) 선종류
;    (W) 선가중치

;  BYB 바이블록으로 객체특성맞추기(BY Block)
;    (A) 모두
;    (C) 색상
;    (T) 선종류
;    (W) 선가중치

;  제작: 2023.12.04
;=====================================================
;-----------------------------------------------------
; BYL 바이레이어로 객체특성맞추기
;-----------------------------------------------------
(defun c:BYL (/ *error* i cmd ent option kw)
  (setq cmd (getvar "cmdecho"))
  (princ "\n바이레이어로 특성을 맞출 객체를 선택해주세요")
  (setq ent (ssget))
  (while (not ent)
    (princ "\n바이레이어로 특성을 맞출 객체를 선택좀해주세요")
    (setq ent (ssget))
  )
  
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (repeat (setq i (sslength ent))
      (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-false)
    )
    (setvar "cmdecho" cmd)
    (princ)
  )
  
  (repeat (setq i (sslength ent))
    (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-true)
  )
  
  (setq option "\n어떤 특성을 바이레이어로 맞춰드릴까요? [다음모두(A)/색상(C)/선종류(T)/선가중치(W)] <A>:")
  (setq kw (strcase (getstring option)))
  (while (not (or (= kw "A") (= kw "C") (= kw "T") (= kw "W") (= kw "")))
    (progn
      (princ "\n제시한 옵션에 없는 키입니다요")
      (setq option "\n어떤 특성을 바이레이어로 맞춰드릴까요? [다음모두(A)/색상(C)/선종류(T)/선가중치(W)] <A>:")
      (setq kw (strcase (getstring option)))
    )
  )
  (setvar "cmdecho" 0)
  (cond
    ((or (= kw "A") (= kw "")) (command "_.CHPROP" ent "" "C" "BYLAYER" "LT" "BYLAYER" "LW" "BYLAYER" ""))
    ((= kw "C") (command "_.CHPROP" ent "" "C" "BYLAYER" ""))
    ((= kw "T") (command "_.CHPROP" ent "" "LT" "BYLAYER" ""))
    ((= kw "W") (command "_.CHPROP" ent "" "LW" "BYLAYER" ""))
  )
  (setvar "cmdecho" cmd)
  (princ "\n따라단! 맞춰드렸습니다")
  (princ)
)

;-----------------------------------------------------
; BYB 바이블록으로 객체특성맞추기
;-----------------------------------------------------
(defun c:BYB (/ *error* i cmd ent option kw)
  (setq cmd (getvar "cmdecho"))
  (princ "\n바이블록으로 특성을 맞출 객체를 선택해주세요")
  (setq ent (ssget))
  (while (not ent)
    (princ "\n바이블록으로 특성을 맞출 객체를 선택좀해주세요")
    (setq ent (ssget))
  )

  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (repeat (setq i (sslength ent))
      (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-false)
    )
    (setvar "cmdecho" cmd)
    (princ)
  )
  
  (repeat (setq i (sslength ent))
    (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-true)
  )
  
  (setq option "\n어떤 특성을 바이블록으로 맞춰드릴까요? [다음모두(A)/색상(C)/선종류(T)/선가중치(W)] <A>:")
  (setq kw (strcase (getstring option)))
  (while (not (or (= kw "A") (= kw "C") (= kw "T") (= kw "W") (= kw "")))
    (progn
      (princ "\n제시한 옵션에 없는 키입니다요")
      (setq option "\n어떤 특성을 바이블록으로 맞춰드릴까요? [다음모두(A)/색상(C)/선종류(T)/선가중치(W)] <A>:")
      (setq kw (strcase (getstring option)))
    )
  )
  (setvar "cmdecho" 0)
  (cond
    ((or (= kw "A") (= kw "")) (command "_.CHPROP" ent "" "C" "BYBLOCK" "LT" "BYBLOCK" "LW" "BYBLOCK" ""))
    ((= kw "C") (command "_.CHPROP" ent "" "C" "BYBLOCK" ""))
    ((= kw "T") (command "_.CHPROP" ent "" "LT" "BYBLOCK" ""))
    ((= kw "W") (command "_.CHPROP" ent "" "LW" "BYBLOCK" ""))
  )
  (setvar "cmdecho" cmd)
  (princ "\n따라단! 맞춰드렸습니다")
  (princ)
)
