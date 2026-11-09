;=====================================================
;  QF 특정속성객체선택
;  만든이 김호영 (@hogiyo95)

;  선택한 객체중에 특정 속성을 가진 객체만 솎아줍니다.

;  제작: 2024.05.28
;=====================================================
; 함수 BeSuit
(defun BeSuit (a b tol)
  (< (abs (- b a)) tol)
); defun 종료

;-----------------------------------------------------
; QF 명령어설정
;-----------------------------------------------------
(defun c:QF (/ ss option kw fullnm i j ent entdat dat42 flag dat)

  (if (not oldQFkw) (setq oldQFkw "B"))
  (setq option (strcat "\n어떤객체를 선택할까요? [블록(B)/해치(H)/와이프아웃(W)/더보기(?)] <" oldQFkw ">:"))
  (setq kw (strcase (getstring option)))
  (if (= kw "?") 
    (progn
      (setq option (strcat "\n[호(A)/블록(B)/원(C)/치수선(D)/타원(E)/해치(H)/선(L)/폴리선(P)/광선(R)/스플라인(S)/문자(T)/와이프아웃(W)/엑스선(X)/구름형리비전(V)] <" oldQFkw ">:"))
      (setq kw (strcase (getstring option)))
    )
  )
  (if (not (member kw (list "A" "B" "C" "D" "E" "H" "L" "P" "R" "S" "T" "W" "X")))
    (setq kw oldQFkw)
  )
  (setq oldQFkw kw)
  
  (cond
    ((= kw "A") (setq fullnm "ARC"))
    ((= kw "B") (setq fullnm "INSERT"))
    ((= kw "C") (setq fullnm "CIRCLE"))
    ((= kw "D") (setq fullnm "*DIMENSION"))
    ((= kw "E") (setq fullnm "ELLIPSE"))
    ((= kw "H") (setq fullnm "HATCH"))
    ((= kw "L") (setq fullnm "LINE"))
    ((= kw "P") (setq fullnm "LWPOLYLINE"))
    ((= kw "R") (setq fullnm "RAY"))
    ((= kw "S") (setq fullnm "SPLINE"))
    ((= kw "T") (setq fullnm "TEXT,MTEXT"))
    ((= kw "W") (setq fullnm "WIPEOUT"))
    ((= kw "X") (setq fullnm "XLINE"))
    ((= kw "V") (setq fullnm "LWPOLYLINE"))
  )

  (setq ss (ssget "I" (list (cons 0 fullnm))))
  (if ss
    (progn
      (if (= kw "V")
        (progn
          (setq i 0)
          (repeat (sslength ss)
            (setq ent (ssname ss i))
            (setq entdat (entget ent))
            (setq dat42 (cdr (assoc 42 entdat)))
            (if (zerop dat42)
              (setq flag T)
              (setq flag nil)
            )
            (setq j 0)
            (while (and (< j (1- (length entdat))) (not flag))
              (setq dat (nth j entdat))
              (if (= (car dat) 42)
                (if (not (BeSuit (cdr dat) dat42 0.00001))
                  (setq flag T)
                )
              )
              (setq j (1+ j))
            )
            (if flag
              (ssdel ent ss)
            )
            (setq i (1+ i))
          )
        )
      )
      (sssetfirst nil ss)
      (princ (strcat "\n해당속성객체 " (itoa (sslength ss)) "개 선택완료!"))
    )
    (progn
      (setq ss (ssget (list (cons 0 fullnm))))
      (if ss
        (progn
          (sssetfirst nil ss)
          (princ (strcat "\n해당속성객체 " (itoa (sslength ss)) "개 선택완료!"))
        )
        (princ "선택하신 객체중에 해당 속성을 가진 녀석은 없었습니다")
      )
    )   
  )
  (princ)
)