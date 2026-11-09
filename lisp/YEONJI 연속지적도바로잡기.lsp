;=====================================================
;  YEONJI 연속지적도바로잡기
;  만든이 김호영 (@hogiyo95)

;  뒤틀린 황천의 연속지적도를 바르게 맞춰줍니다.
;  비슷하던 지적선역시 더 정확하게 맞출 수 있습니다.
;  정확한 경계점좌표를 가진 1개필지를 확보해두셔야합니다.

;  'YEONJI'를 입력하여 작동시킵니다.
;  1) 뒤틀림을 복원할 객체를 선택합니다.
;  2) 기준점을 경계점좌표의 해당위치에 맞춥니다.
;  3) 참조할 원본벡터와 그 변경벡터 두 쌍을 지정합니다.
;  4) 계산된 변환값을 확인하고 진행시킵니다.
;  5) 끝

;  제작: 2024.01.20
;=====================================================
;-----------------------------------------------------
; 보조함수설정
;-----------------------------------------------------
; 함수 GetYeonjiData
(defun GetYeonjiData (x1 y1 x2 y2 x3 y3 x4 y4 / ScaleX ScaleY theta)
  (if (and (/= (* x2 y3) (* y1 x4)) (/= (* x1 y4) (* y2 x3)))
    (if 
      (= 
        (* (- (* x2 x3) (* x1 x4)) (- (* x2 y3) (* y1 x4)))
        (* (- (* y2 y3) (* y1 y4)) (- (* x1 y4) (* y2 x3)))
      )
      (princ "\nCASE A: Accurate"); 계산식이 정확히 맞는 경우
      (princ "\nCASE B: Be Suite"); 계산식이 맞지않아 비슷하게 맞출경우
    )
    (if (= (- (* x2 y3) (* y1 x4)) (- (* x1 y4) (* y2 x3)))
      (princ "\nCASE A: Accurate"); 계산식이 정확히 맞는 경우
      (princ "\nCASE B: Be Suite"); 계산식이 맞지않아 비슷하게 맞출경우
    )
  )
  (cond 
    ((or (= (* x2 x3) (* x1 x4)) (= (* y2 y3) (* y1 y4))); atan 분자 0
     (progn
       (setq theta 0)
       (if (= x1 0) (setq ScaleX (/ x4 x3)) (setq ScaleX (/ x2 x1)))
       (if (= y1 0) (setq ScaleY (/ y4 y3)) (setq ScaleY (/ y2 y1)))
     ))
    ((or (= (* x2 y3) (* y1 x4)) (= (* y2 x3) (* x1 y4))); atan 분모 0
     (progn
       (setq theta (/ pi 2))
       (if (= x1 0) (setq ScaleX (/ y4 x3)) (setq ScaleX (/ y2 x1)))
       (if (= y1 0) (setq ScaleY (- (/ x4 y3))) (setq ScaleY (- (/ x2 y1))))
     ))
    (T
     (progn
       (setq theta (atan (- (* x2 x3) (* x1 x4)) (- (* x1 y4) (* y2 x3))))
       (if (> theta (/ pi 2)) (setq theta (- theta pi))); -90도에서 +90도로 범위제한
       (if (= x1 0) 
         (setq ScaleX (/ (+ (* x4 (cos theta)) (* y4 (sin theta))) x3))
         (setq ScaleX (/ (+ (* x2 (cos theta)) (* y2 (sin theta))) x1))
       )
       (if (= y1 0) 
         (setq ScaleY (/ (- (* y4 (cos theta)) (* x4 (sin theta))) y3)) 
         (setq ScaleY (/ (- (* y2 (cos theta)) (* x2 (sin theta))) y1))
       )
     ))
  )
  (list ScaleX ScaleY theta)
); defun 종료
;-----------------------------------------------------
; YEONJI 메인명령어설정
;-----------------------------------------------------
(defun C:YEONJI (/ *error* cmd entss i PS P0 P1 P2 P3 P4 flag
                 x1 y1 x2 y2 x3 y3 x4 y4 YJdata ScaleX ScaleY 
                 theta xstr ystr thstr bname option kw)              
  (setq entss (ssget))
  (setq cmd (getvar 'CMDECHO))
  (setq angd (getvar 'ANGDIR))
  (setvar 'CMDECHO 0)
  (command "UNDO" "BE")
  (setvar 'CMDECHO 1)
  (setvar 'ANGDIR 0)
  
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if entss
      (repeat (setq i (sslength entss))
        (vla-highlight (vlax-ename->vla-object (ssname entss (setq i (1- i)))) :vlax-false)
      )
    )
    (setvar 'ANGDIR angd)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (princ)
  )

  (repeat (setq i (sslength entss))
    (vla-highlight (vlax-ename->vla-object (ssname entss (setq i (1- i)))) :vlax-true)
  )

  (setq PS (getpoint "\n기준점을 맞춰주세요"))
  (setq P0 (getpoint PS "\n기준점을 맞춰주세요"))
  (if P0 
    (command "_MOVE" entss "" PS P0)
    (setq P0 PS)
  )
  (repeat (setq i (sslength entss))
    (vla-highlight (vlax-ename->vla-object (ssname entss (setq i (1- i)))) :vlax-true)
  )
  
  (setq flag nil)
  (while (not flag)
    (while (not P1) (setq P1 (getpoint P0 "\n첫번째 원본벡터 지정")))
    (setq x1 (- (car P1) (car P0)))
    (setq y1 (- (cadr P1) (cadr P0)))
    (if (= x1 y1 0) 
      (progn
        (setq P1 nil)
        (princ "\n삐빅! 벡터의 방향이 정해지지 않았습니다.")
      ) 
      (setq flag T)
    )
  )

  (setq flag nil)
  (while (not flag)
    (while (not P2) (setq P2 (getpoint P0 "\n변경될 벡터 지정")))
    (setq x2 (- (car P2) (car P0)))
    (setq y2 (- (cadr P2) (cadr P0)))
    (if (= x2 y2 0) 
      (progn
        (setq P2 nil)
        (princ "\n삐빅! 벡터의 방향이 정해지지 않았습니다.")
      ) 
      (setq flag T)
    )
  )

  (setq flag nil)
  (while (not flag)
    (while (not P3) (setq P3 (getpoint P0 "\n두번째 원본벡터 지정")))
    (setq x3 (- (car P3) (car P0)))
    (setq y3 (- (cadr P3) (cadr P0)))
    (if (= x3 y3 0) 
      (progn
        (setq P3 nil)
        (princ "\n삐빅! 벡터의 방향이 정해지지 않았습니다.")
      ) 
      (if (or (= x1 x3 0) (= (* x3 y1) (* x1 y3)))
        (progn
          (setq P3 nil)
          (princ "\n삐빅! 두 원본벡터가 일직선상에 있습니다.")
        )
        (setq flag T)
      )
    )
  )

  (setq flag nil)
  (while (not flag)
    (while (not P4) (setq P4 (getpoint P0 "\n변경될 벡터 지정")))
    (setq x4 (- (car P4) (car P0)))
    (setq y4 (- (cadr P4) (cadr P0)))
    (if (= x4 y4 0)
      (progn
        (setq P4 nil)
        (princ "\n삐빅! 벡터의 방향이 정해지지 않았습니다.")
      ) 
      (if (or (= x2 x4 0) (= (* x4 y2) (* x2 y4)))
        (progn
          (setq P4 nil)
          (princ "\n삐빅! 두 변경벡터가 일직선상에 있습니다.")
        )
        (setq flag T)
      )
    )
  )
  
  (setq flag nil)
  (setq i 1)
  (while (not flag)
    (setq bname (strcat "YEONJI-0" (itoa i)))
    (if (tblsearch "BLOCK" bname)
      (setq i (1+ i))
      (setq flag T)
    )
  )
  
  (setq YJdata (GetYeonjiData x1 y1 x2 y2 x3 y3 x4 y4))
  (setq ScaleX (car YJdata))
  (setq ScaleY (cadr YJdata))
  (setq theta (caddr YJdata))

  (if (= ScaleX 1)
    (setq xstr "그대로")
    (setq xstr (rtos ScaleX 2 2))
  )
  (if (= ScaleY 1)
    (setq ystr "그대로")
    (setq ystr (rtos ScaleY 2 2))
  )
  (if (= theta 0)
    (setq thstr "회전은 없습")
    (setq thstr (strcat "회전각 " (rtos (* theta (/ 180 pi)) 2 2) "도 입"))
  )
  
  (setq option 
    (strcat "\nX축배율은 " xstr ", Y축배율은 " ystr "에 " thstr "니다. [진행시켜!(Y)/멈춰!!(N)]: <Y>")
  )
  (setq kw (strcase (getstring option)))
  (if (/= kw "N")
    (progn
      (setvar 'CMDECHO 0)
      (command "_-BLOCK" bname P0 entss "")
      (setq entss nil)
      (command "_-INSERT" bname P0 ScaleX ScaleY theta)
      (command "_ROTATE" (entlast) "" P0 (* theta (/ 180 pi)))
      (setvar 'ANGDIR angd)
      (command "UNDO" "E")
      (setvar 'CMDECHO cmd)
      (princ "\n영차! 뒤틀린 연속지적도를 바로잡았어요")
    )
    (progn
      (princ "\n멈춰!!")
      (repeat (setq i (sslength entss))
        (vla-highlight (vlax-ename->vla-object (ssname entss (setq i (1- i)))) :vlax-false)
      )
      (setvar 'ANGDIR angd)
      (setvar 'CMDECHO 0)
      (command "UNDO" "E")
      (setvar 'CMDECHO cmd)
    )
  )
  (princ)
); defun 종료