;=====================================================
;  PDD 폴리선에서치수선뽑기
;  만든이 김호영 (@hogiyo95)

;  Polyline Drag Dimension
;  선택한 폴리라인의 정점들을 기준으로
;  선택된 양식의 치수선을 그려줍니다.
;  선형치수와 각도치수를 선택가능합니다.

;  제작: 2024.11.26
;=====================================================
;-----------------------------------------------------
; 함수설정
;-----------------------------------------------------
;   함수01. SaigapCheck 범위 내의 숫자인지 확인
(defun SaigapCheck (target bnd1 bnd2)
  (if (or 
        (and (> target bnd1) (< target bnd2)) 
        (and (< target bnd1) (> target bnd2))
      )
  T
  )
);함수01 defun 종료
;-----------------------------------------------------
;   함수02. GetPolyVtx 폴리선의 정점리스트 획득
(defun GetPolyVtx (EntLst / VLst)
  (setq VLst nil)
  (foreach yoso EntLst
    (if (= (car yoso) 10)
      (setq VLst (cons (cdr yoso) VLst))
    )
  )
  (reverse VLst)
);함수02 defun 종료
;-----------------------------------------------------
;   함수03. BeSuitPnt
(defun BeSuitPnt (pnt1 pnt2 tol)
  (< (sqrt (+ (expt (- (car pnt2) (car pnt1)) 2) 
              (expt (- (cadr pnt2) (cadr pnt1)) 2)
           )
     ) 
     tol
  )
);함수03 defun 종료
;-----------------------------------------------------
;   함수04. DimKindCheck 치수선의 종류확인
(defun DimKindCheck (dimdat / kind)
  (setq kind (cdr (assoc 0 dimdat)))
  (cond 
    ((= "DIMENSION" kind)
     (progn
       (setq lst100 nil)
       (foreach yoso dimdat
         (if (= (car yoso) 100)
           (setq lst100 (cons (cdr yoso) lst100))
         )
       )
       (cond
         ((member "AcDbRadialDimension" lst100) (setq kind "RAD"))
         ((member "AcDb2LineAngularDimension" lst100) (setq kind "ANG"))
         ((member "AcDb3PointAngularDimension" lst100) (setq kind "ANG"))
         (T (setq kind "LIN"))
       )
    ))
    ((= "ARC_DIMENSION" kind) (setq kind "ARC"))
    (T (setq kind nil))
  )
  kind
);함수04 defun 종료
;-----------------------------------------------------
; PDD 메인명령어설정
;-----------------------------------------------------
(defun c:PDD (/ *error* cmd blm osm otm lpr tol cpm PDDss pl pldat plvtxlst dim dimdat dimkind caseLA 
              dimpnt dimang dim10 giulgi vtx1 vtx2 theta mptxv mptyv mpt vecpnt beta dimdir ofd i 
              dimrot sttpnt endpnt diment dim11 dim13 dim14 dim15 dim16 dimlay dimpnt dimang dimrad 
              vtx3 theta1 theta2)
  (setq cmd (getvar "CMDECHO"))
  (setq blm (getvar "BLIPMODE"))
  (setq osm (getvar "OSMODE"))
  (setq otm (getvar "ORTHOMODE"))
  (setq lpr (getvar "LUPREC"))
  (setq tol (/ (float 1) (expt 10 lpr)))
  (setq cpm (getvar "COPYMODE"))
  (setvar "CMDECHO" 0)
  (command "UNDO" "BE")
  
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*") 
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar "OSMODE" osm)
    (setvar "ORTHOMODE" otm)
    (setvar "BLIPMODE" blm)
    (setvar "COPYMODE" cpm)
    (if pl (redraw pl 4))
    (if dim (redraw dim 4))
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ)
  ); 에러대응 함수설정
  
  (vl-load-com)
  (setvar "OSMODE" 0)
  (setvar "BLIPMODE" 0)
  (setvar "COPYMODE" 1)
  (setq PDDss (ssadd))
  (setq pl nil)
  (while (not pl)
    (setq pl (car (entsel "\n치수선을 뽑아낼 폴리선을 선택해주세요!")))
    (if pl 
      (progn
        (setq pldat (entget pl))
        (if (/= "LWPOLYLINE" (cdr (assoc 0 pldat)))
          (setq pl nil)
        )
      )
    )
  )
  (redraw pl 3)
  (setq plvtxlst (GetPolyVtx pldat))
  (if (= 1 (cdr (assoc 70 pldat)))
    (if (not (BeSuitPnt (car plvtxlst) (last plvtxlst) tol))
      (setq plvtxlst (cons (last plvtxlst) plvtxlst))
    )
  )
  
  (setq dim nil)
  (while (not dim)
    (setq dim (car (entsel "\n치수선을 지정해주세요(선형 또는 각도)")))
    (if dim
      (progn
        (setq dimdat (entget dim))
        (setq dimkind (DimKindCheck dimdat))
        (cond
          ((not dimkind) (setq dim nil))
          ((= dimkind "LIN") (setq caseLA T))
          ((= dimkind "ANG") (setq caseLA nil))
          (T (setq dim nil))
        )
      )
    )
  )
  (redraw dim 3)
  
  (if caseLA
    (progn
      (setq dimpnt (cdr (assoc 13 dimdat)))
      (setq dimang (cdr (assoc 50 dimdat)))
      (setq dim10 (cdr (assoc 10 dimdat)))
      (cond 
        ((= dimang 0) 
         (if (< (cadr dim10) (cadr dimpnt))
           (setq dimang (+ pi dimang))
        ))
        ((= dimang (/ pi 2)) 
         (if (> (car dim10) (car dimpnt))
           (setq dimang (+ pi dimang))
        ))
        ((= dimang pi) 
         (if (> (cadr dim10) (cadr dimpnt))
           (setq dimang (+ pi dimang))
        ))
        ((= dimang (/ (* 3 pi) 2)) 
         (if (< (car dim10) (car dimpnt))
           (setq dimang (+ pi dimang))
        ))
        ((SaigapCheck dimang (/ pi 2) (/ (* 3 pi) 2)) 
         (progn
           (setq giulgi (/ (float (sin dimang)) (cos dimang)))
           (if (> (- (cadr dim10) (* giulgi (car dim10))) (- (cadr dimpnt) (* giulgi (car dimpnt))))
             (setq dimang (+ pi dimang))
           )
        ))
        (T
         (progn
           (setq giulgi (/ (float (sin dimang)) (cos dimang)))
           (if (< (- (cadr dim10) (* giulgi (car dim10))) (- (cadr dimpnt) (* giulgi (car dimpnt))))
             (setq dimang (+ pi dimang))
           )
        ))
      )
      (if (>= dimang (* 2 pi)) (setq dimang (- dimang (* 2 pi))))
      ;(princ "\ndimang: ")
      ;(princ dimang)
      (setq vtx1 (car plvtxlst))
      (setq vtx2 (cadr plvtxlst))
      (setq theta (angle vtx1 vtx2))
      (setq mptxv (/ (+ (car vtx1) (car vtx2)) (float 2)))
      (setq mptyv (/ (+ (cadr vtx1) (cadr vtx2)) (float 2)))
      (setq mpt (trans (list mptxv mptyv) 0 1))
      (setq vecpnt nil)
      (setvar "ORTHOMODE" 0)
      (while (not vecpnt)
        (setq vecpnt (getpoint mpt "\n어느쪽으로 그릴까요?"))
        (if vecpnt 
          (progn
            (setq beta (angle mpt vecpnt))
            (cond
              ((equal theta beta tol) (setq vecpnt nil))
              ((equal (+ theta pi) beta tol) (setq vecpnt nil))
              ((equal (- theta pi) beta tol) (setq vecpnt nil))
              ((and (> beta theta) (< beta (+ theta pi))) (setq dimdir (/ pi 2)))
              ((and (< beta theta) (> beta (- theta pi))) (setq dimdir (/ pi -2)))
              ((< beta (- theta pi)) (setq dimdir (/ pi 2)))
              ((> beta (+ theta pi)) (setq dimdir (/ pi -2)))
            )
            (if (not vecpnt) (princ "\n방향벡터가 부정확합니다."))
          )
        )
      )
      ;(princ "\ndimdir: ")
      ;(princ dimdir)
      (setvar "ORTHOMODE" otm)
      (setq ofd nil)
      (if (not oldPDD) (setq oldPDD 0))
      (setq option (strcat "\n얼마나 띄워서 시작할까요? <" (rtos oldPDD 2 2) ">:"))
      (setq ofd (getreal option))
      (if (not ofd) 
        (setq ofd oldPDD)
        (setq oldPDD ofd)
      )
      (setq i 0)
      (setq vtx2 (nth i plvtxlst))
      (repeat (1- (length plvtxlst))
        (setq i (1+ i))
        (setq vtx1 vtx2)
        (setq vtx2 (nth i plvtxlst))
        (setq theta (angle vtx1 vtx2))
        (setq dimrot (+ theta dimdir))
        ;(princ dimrot)
        (if (>= dimrot (* 2 pi)) (setq dimrot (- dimrot (* 2 pi))))
        (if (<= dimrot (* -2 pi)) (setq dimrot (+ dimrot (* 2 pi))))
        (setq sttpnt (polar vtx1 dimrot ofd))
        (setq endpnt (polar vtx2 dimrot ofd))
        (if (minusp dimdir)
          (progn
            (command "_COPY" dim "" (trans dimpnt 0 1) (trans endpnt 0 1))
            (setq diment (entlast))
            (ssadd diment PDDss)
            (command "_ROTATE" diment "" (trans endpnt 0 1) (angtos (+ (- theta dimang) pi)))
            (setq dimdat (entget diment))
            (setq dimdat (subst (cons 14 sttpnt) (assoc 14 dimdat) dimdat))
            (entmod dimdat)
          )
          (progn
            (command "_COPY" dim "" (trans dimpnt 0 1) (trans sttpnt 0 1))
            (setq diment (entlast))
            (ssadd diment PDDss)
            (command "_ROTATE" diment "" (trans sttpnt 0 1) (angtos (- theta dimang)))
            (setq dimdat (entget diment))
            (setq dimdat (subst (cons 14 endpnt) (assoc 14 dimdat) dimdat))
            (entmod dimdat)
          )
        )

      )
    )
    (progn
      (if (< (length plvtxlst) 3)
        (progn
          (princ "\n각도를 배치시키려면 폴리선의 정점이 3개 이상이어야합니다.")
          (exit)
        )
      )
      (setq dim10 (cdr (assoc 10 dimdat)))
      (setq dim11 (cdr (assoc 11 dimdat)))
      (setq dim13 (cdr (assoc 13 dimdat)))
      (setq dim14 (cdr (assoc 14 dimdat)))
      (setq dim15 (cdr (assoc 15 dimdat)))
      (setq dim16 (cdr (assoc 16 dimdat)))
      (setq dimlay (cdr (assoc 8 dimdat)))
      (setq dimpnt (inters dim10 dim15 dim13 dim14 nil))
      (setq dimang (angle dimpnt dim11))
      (setq dimrad (sqrt (+ (expt (- (car dim16) (car dimpnt)) 2) (expt (- (cadr dim16) (cadr dimpnt)) 2))))
      
      (setq vtx1 (car plvtxlst))
      (setq vtx2 (cadr plvtxlst))
      (setq vtx3 (caddr plvtxlst))
      (setq theta1 (angle vtx2 vtx1))
      (setq theta2 (angle vtx2 vtx3))
      (setq vecpnt nil)
      (setvar "ORTHOMODE" 0)
      (while (not vecpnt)
        (setq vecpnt (getpoint (trans vtx2 0 1) "\n어느쪽으로 그릴까요?"))
        (if vecpnt 
          (progn
            (setq beta (angle vtx2 vecpnt))
            (cond
              ((equal theta1 beta tol) (setq vecpnt nil))
              ((equal theta2 beta tol) (setq vecpnt nil))
              (T 
                (progn
                  (if (< theta2 theta1) (setq theta2 (+ theta2 (* 2 pi))))
                  (if (< beta theta1) (setq beta (+ beta (* 2 pi))))
                  (if (SaigapCheck beta theta1 theta2) 
                    (setq dimdir 0)
                    (setq dimdir pi)
                  )
              ))
            )
            (if (not vecpnt) (princ "\n방향벡터가 부정확합니다."))
          )
        )
      )
      (setvar "ORTHOMODE" otm)
      (setq i 0)
      (setq vtx3 (nth i plvtxlst))
      (setq i (1+ i))
      (setq vtx2 vtx3)
      (setq vtx3 (nth i plvtxlst))
      (repeat (- (length plvtxlst) 2)
        (setq i (1+ i))
        (setq vtx1 vtx2)
        (setq vtx2 vtx3)
        (setq vtx3 (nth i plvtxlst))
        (setq theta1 (angle vtx2 vtx1))
        (setq theta2 (angle vtx2 vtx3))
        (if (< theta2 theta1) (setq theta2 (+ theta2 (* 2 pi))))
        (setq dimrot (+ (/ (+ theta1 theta2) (float 2)) dimdir))
        (command "_COPY" dim "" (trans dimpnt 0 1) (trans vtx2 0 1))
        (setq diment (entlast))
        (ssadd diment PDDss)
        (command "_ROTATE" diment "" (trans vtx2 0 1) (angtos (- dimrot dimang)))
        (setq sttpnt (polar vtx2 (+ pi theta1) dimrad))
        (setq endpnt (polar vtx2 (+ pi theta2) dimrad))
        (setq dimdat (entget diment))
        (setq dimdat (subst (cons 10 vtx2) (assoc 10 dimdat) dimdat))
        (setq dimdat (subst (cons 15 sttpnt) (assoc 15 dimdat) dimdat))
        (setq dimdat (subst (cons 13 vtx2) (assoc 13 dimdat) dimdat))
        (setq dimdat (subst (cons 14 endpnt) (assoc 14 dimdat) dimdat))
        (entmod dimdat)
        (if (< (- theta2 theta1) pi)
          (if (not (zerop dimdir))
            (progn
              (entmake (list (cons 0 "LINE") (cons 8 dimlay) (cons 10 vtx2) (cons 11 sttpnt)))
              (ssadd (entlast) PDDss)
              (entmake (list (cons 0 "LINE") (cons 8 dimlay) (cons 10 vtx2) (cons 11 endpnt)))
              (ssadd (entlast) PDDss)
            )
          )
          (if (zerop dimdir)
            (progn
              (entmake (list (cons 0 "LINE") (cons 8 dimlay) (cons 10 vtx2) (cons 11 sttpnt)))
              (ssadd (entlast) PDDss)
              (entmake (list (cons 0 "LINE") (cons 8 dimlay) (cons 10 vtx2) (cons 11 endpnt)))
              (ssadd (entlast) PDDss)
            )
          )
        )

      )
    )
  )
  (redraw pl 4)
  (redraw dim 4)
  (setq PDDss (cadr (sssetfirst nil PDDss)))
  (princ "\n폴리선에서 치수선뽑아내기 완료")
  (setvar "OSMODE" osm)
  (setvar "ORTHOMODE" otm)
  (setvar "BLIPMODE" blm)
  (setvar "COPYMODE" cpm)
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ)
);defun 종료