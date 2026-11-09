;=====================================================
;  CD 중심선긋기보조
;  만든이 김호영 (@hogiyo95)

;  Centerline Doumi
;  선택한 두 점을 기준으로 중심선을
;  긋는 것을 도와줍니다.
;  수직수평도우미를 켤 경우,
;  현재 UCS에서의 직교방향으로만
;  XLINE을 생성합니다.
;  명령어 "CD"를 통해 생성된 XLINE은
;  명령어 "CDD"로 한 번에 지울 수 있습니다.

;  제작: 2024.10.30
;=====================================================
;-----------------------------------------------------
; 메인명령어설정
;-----------------------------------------------------
(defun c:CD (/ *error* tol uxd cmd option kw alpha spt1 spt2 mptxv mptyv mpt theta ent)
  (princ "\n중심선긋기보조 명령접수!")
  (if (not CDDss) 
    (setq CDDss (ssadd))
  )
  (setq tol (/ (float 1) (expt 10 (getvar "LUPREC"))))
  (setq uxd (getvar "UCSXDIR"))
  (setq cmd (getvar "CMDECHO"))
  (command "undo" "be")
  
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if ent (ssadd ent CDss))
    (command-s "undo" "e")
    (princ)
  ) 

  ; 과정01. 사용자로부터 보조정점 확보
  (if (not oldCD) (setq oldCD "Y"))
  (setq option (strcat "\n수직수평 도우미를 켤까요? [예(Y)/아니오(N)] <" oldCD ">:"))
  (setq kw (strcase (getstring option)))
  (if (or (= kw "Y") (= kw "N")) 
    (setq oldCD kw) 
    (setq kw oldCD)
  )
  (cond 
    ((zerop (car uxd)) (setq alpha (/ pi 2)))
    ((zerop (cadr uxd)) (setq alpha 0))
    ((equal (/ (float (car uxd)) (cadr uxd)) 0 tol) (setq alpha (/ pi 2)))
    ((equal (/ (float (cadr uxd)) (car uxd)) 0 tol) (setq alpha 0))
    (T (setq alpha (atan (/ (float (cadr uxd)) (car uxd)))))
  )
  
  (setq spt1 (getpoint "\n기준이 될 첫 점"))
  (while spt1
    (setq spt2 (getpoint spt1 "\n나머지 한 점"))
    (setq mptxv (/ (+ (car spt1) (car spt2)) (float 2)))
    (setq mptyv (/ (+ (cadr spt1) (cadr spt2)) (float 2)))
    (setq mpt (trans (list mptxv mptyv) 1 0))
    (cond
      ((equal (car spt1) (car spt2) tol) (setq theta 0))
      ((equal (cadr spt1) (cadr spt2) tol) (setq theta (/ pi 2)))
      (T (setq theta (atan (/ (float (- (car spt2) (car spt1))) (- (cadr spt1) (cadr spt2))))))
    )
    (if (= kw "Y")
      (if (zerop alpha)
        (if (and (< theta (/ pi 4)) (> theta (/ pi -4)))
          (setq theta 0)
          (setq theta (/ pi 2))
        )
        (progn
          (setq beta1 (+ alpha (/ pi 4)))
          (while (> beta1 (/ pi 2))
            (setq beta1 (- beta1 pi))
          )
          (while (< beta1 (/ pi -2))
            (setq beta1 (+ beta1 pi))
          )
          (setq beta2 (- alpha (/ pi 4)))
          (while (> beta2 (/ pi 2))
            (setq beta2 (- beta2 pi))
          )
          (while (< beta2 (/ pi -2))
            (setq beta2 (+ beta2 pi))
          )
          (if (and (< theta (max beta1 beta2)) (> theta (min beta1 beta2)))
            (setq theta alpha)
            (setq theta (+ alpha (/ pi 2)))
          )
        )
      )
    )
    (cond
      ((zerop theta) 
       (progn
         (entmake (list 
                    (cons 0 "XLINE")
                    (cons 100 "AcDbEntity")
                    (cons 100 "AcDbXline")
                    (cons 10 mpt)
                    (cons 11 (list 1 0 0))
                  )
         )
         (setq ent (entlast))
      ))
      ((= theta (/ pi 2)) 
       (progn
         (entmake (list 
                    (cons 0 "XLINE")
                    (cons 100 "AcDbEntity")
                    (cons 100 "AcDbXline")
                    (cons 10 mpt)
                    (cons 11 (list 0 1 0))
                  )
         )
         (setq ent (entlast))
      ))
      (T 
       (progn
         (entmake (list 
                    (cons 0 "XLINE")
                    (cons 100 "AcDbEntity")
                    (cons 100 "AcDbXline")
                    (cons 10 mpt)
                    (cons 11 (list (cos theta) (sin theta) 0))
                  )
         )
         (setq ent (entlast))
      ))
    )

    ;(setq dpt1 (getpoint "\n그을 선분의 시작점"))
    ;(setq dpt2 (getpoint dpt1 "\n그을 선분의 끝점"))
    ;(entmake (list 
    ;           (cons 0 "LWPOLYLINE")
    ;           (cons 100 "AcDbEntity")
    ;           (cons 100 "AcDbPolyline")
    ;           (cons 90 2)
    ;           (cons 38 0)
    ;           (cons 10 dpt1)
    ;           (cons 10 dpt2)
    ;         )
    ;)
    (ssadd ent CDDss)
    ;(redraw ent 3)
    (setq spt1 (getpoint "\n기준이 될 첫 점"))
  )
  
  (command "undo" "e")  
  (princ)
); defun 종료

(defun c:CDD (/ i dellst ent)
  (command "undo" "be")
  (if CDDss
    (progn
      (setq i 0)
      (setq dellst nil)
      (repeat (sslength CDDss)
        (setq ent (ssname CDDss i))
        (if (entget ent)
          (setq dellst (cons ent dellst))
        )
        (setq i (1+ i))
      )
      (foreach yoso dellst
        (entdel yoso)
      )
      (setq CDDss nil)
    )
  )
  (princ "\n중심선긋기보조선 제거완료")
  (command "undo" "e")
  (princ)
)