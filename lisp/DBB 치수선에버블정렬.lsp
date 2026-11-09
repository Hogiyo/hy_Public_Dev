;=====================================================
;  DBB 치수선에버블정렬
;  만든이 김호영 (@hogiyo95)

;  Dim BuBble
;  선택한 치수선들을 확인하여 끝점마다
;  선택한 버블객체를 복사해줍니다.
;  문자나 여러줄문자, 속성정의블록은
;  진행방향에 따라 숫자가 증감됩니다.

;  제작: 2024.11.29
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
;   함수05. PlusNforString
(defun PlusNforString (str n inja / prenumstr numstr aftnumstr i flag sign)
  (if str 
    (progn
      (setq prenumstr "")
      (setq numstr "")
      (setq aftnumstr "")
      (setq flag nil)
      (setq sign nil)
      (setq i (strlen str))
      (repeat (strlen str)
        (setq char (substr str i 1))
        (if flag 
          (if (not (wcmatch char "#"))
            (setq sign T)
          )
        )
        (if sign 
          (setq prenumstr (strcat char prenumstr))
          (if (wcmatch char "#")
            (progn
              (setq numstr (strcat char numstr))
              (setq flag T)
            )
            (setq aftnumstr (strcat char aftnumstr))
          )
        )
        (setq i (1- i))
      )
      (if (/= "" numstr)
        (if inja 
          (setq numstr (itoa (+ (atoi numstr) n)))
          (setq numstr (itoa (- (atoi numstr) n)))
        )
      )
      (strcat prenumstr numstr aftnumstr)
    )
    nil
  )
);함수05 defun 종료
;-----------------------------------------------------
;   함수06. LM:vl-getattributevalues
(defun LM:vl-getattributevalues ( blk )
    (mapcar '(lambda ( att ) (cons (vla-get-tagstring att) (vla-get-textstring att))) (vlax-invoke blk 'getattributes))
);함수06 defun 종료
;-----------------------------------------------------
;   함수07. LM:vl-setattributevalue
(defun LM:vl-setattributevalue ( blk tag val )
    (setq tag (strcase tag))
    (vl-some
       '(lambda ( att )
            (if (= tag (strcase (vla-get-tagstring att)))
                (progn (vla-put-textstring att val) val)
            )
        )
        (vlax-invoke blk 'getattributes)
    )
);함수07 defun 종료
;-----------------------------------------------------
;   함수08. GetNearPntfromList
(defun GetNearPntfromList (pnt ptlst / i npt sdist dist cpt)
  (setq i 0)
  (setq sdist 1e308)
  (setq npt nil)
  (repeat (length ptlst)
    (setq cpt (nth i ptlst))
    (setq dist (sqrt (+ (expt (- (car cpt) (car pnt)) 2) (expt (- (cadr cpt) (cadr pnt)) 2))))
    (if (> sdist dist)
      (progn
        (setq sdist dist)
        (setq npt cpt)
      )
    )
    (setq i (1+ i))
  )
  npt
);함수08 defun 종료
;-----------------------------------------------------
; DBB 메인명령어설정
;-----------------------------------------------------
(defun c:DBB (/ *error* cmd blm osm otm lpr tol cpm DBBss press dimss i dimanglst dim 
              dimss dimdat dimang dim10 dim13 giulgi flag bubss ent bubpnt theta dimpntlst
              arr13 sangsu10 sangsu13 xv yv bubcar bubcadr sangsubb bubadd arr10 okdimpntlst
              pnt1 pnt2 lowerpntlst upperpntlst dimpnt entl entdat kind dat01 new01 vlablk 
              attdatlst yoscar yoscdr newcdr dir vecpnt vecadd inja wcs ucsch)
  (setq cmd (getvar "CMDECHO"))
  (setq blm (getvar "BLIPMODE"))
  (setq osm (getvar "OSMODE"))
  (setq otm (getvar "ORTHOMODE"))
  (setq lpr (getvar "LUPREC"))
  (setq tol (/ (float 1) (expt 10 lpr)))
  (setq cpm (getvar "COPYMODE"))
  (setq wcs (getvar "WORLDUCS"))
  (setq ucsch nil)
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
    (if ucsch
      (command-s "UCS" "P")
    )
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ)
  ); 에러대응 함수설정
  
  (vl-load-com)
  (setvar "BLIPMODE" 0)
  (setvar "COPYMODE" 1)
  (if (zerop wcs)
    (progn
      (command "UCS" "W")
      (setq ucsch T)
    )
  )
  (setq DBBss (ssadd))
  (princ "\n작업할 치수선 선택")
  (setq press (ssget (list (cons 0 "DIMENSION"))))
  (setq dimss (ssadd))
  (setq i 0)
  (setq dimanglst nil)
  (repeat (sslength press)
    (setq dim (ssname press i))
    (setq dimdat (entget dim))
    (if (= "LIN" (DimKindCheck dimdat))
      (progn
        (ssadd dim dimss)
        ;(redraw dim 3)
        (setq dimang (cdr (assoc 50 dimdat)))
        (setq dim10 (cdr (assoc 10 dimdat)))
        (setq dim13 (cdr (assoc 13 dimdat)))
        (cond 
          ((= dimang 0) 
           (if (< (cadr dim10) (cadr dim13))
             (setq dimang (+ pi dimang))
          ))
          ((= dimang (/ pi 2)) 
           (if (> (car dim10) (car dim13))
             (setq dimang (+ pi dimang))
          ))
          ((= dimang pi) 
           (if (> (cadr dim10) (cadr dim13))
             (setq dimang (+ pi dimang))
          ))
          ((= dimang (/ (* 3 pi) 2)) 
           (if (< (car dim10) (car dim13))
             (setq dimang (+ pi dimang))
          ))
          ((SaigapCheck dimang (/ pi 2) (/ (* 3 pi) 2)) 
           (progn
             (setq giulgi (/ (float (sin dimang)) (cos dimang)))
             (if (> (- (cadr dim10) (* giulgi (car dim10))) (- (cadr dim13) (* giulgi (car dim13))))
               (setq dimang (+ pi dimang))
             )
          ))
          (T
           (progn
             (setq giulgi (/ (float (sin dimang)) (cos dimang)))
             (if (< (- (cadr dim10) (* giulgi (car dim10))) (- (cadr dim13) (* giulgi (car dim13))))
               (setq dimang (+ pi dimang))
             )
          ))
        )
        (if (>= dimang (* 2 pi)) (setq dimang (- dimang (* 2 pi))))
        (if dimanglst
          (progn
            (setq flag nil)
            (foreach yoso dimanglst
              (if (equal dimang yoso tol)
                (setq flag T)
              )
            )
            (if (not flag)
              (setq dimanglst (cons dimang dimanglst))
            )
          )
          (setq dimanglst (cons dimang dimanglst))
        )
      )
    )
    (setq i (1+ i))
  )
  (if (not dimss)
    (progn
      (princ "\n선택된 객체중에 선형치수선이 없습니다.")
      (exit)
    )
  )
  (if (> (length dimanglst) 1)
    (progn
      (princ "\n방향이 다른 치수선이 포함되어있습니다.")
      (exit)
    )
  )
  (princ "\n배열할 버블선택")
  (setq bubss (ssget))
  (setq i 0)
  (repeat (sslength bubss)
    (setq ent (ssname bubss i))
    (ssadd ent DBBss)
    (setq i (1+ i))
  )
  (setq bubpnt (getpoint "\n기준점 선택"))
  (setvar "OSMODE" 0)
  
  (setq theta (car dimanglst))
  (setq i 0)
  (setq dimpntlst nil)
  (repeat (sslength dimss)
    (setq dim (ssname dimss i))
    (setq dimdat (entget dim))
    (setq dim10 (cdr (assoc 10 dimdat)))
    (setq dim13 (cdr (assoc 13 dimdat)))
    (cond
      ((= theta 0) (setq arr13 (list (car dim13) (cadr dim10))))
      ((= theta (/ pi 2)) (setq arr13 (list (car dim10) (cadr dim13))))
      ((= theta pi) (setq arr13 (list (car dim13) (cadr dim10))))
      ((= theta (/ (* 3 pi) 2)) (setq arr13 (list (car dim10) (cadr dim13))))
      (T 
       (progn
         (setq giulgi (/ (sin theta) (float (cos theta))))
         (setq sangsu10 (- (cadr dim10) (* giulgi (car dim10))))
         (setq sangsu13 (- (cadr dim13) (* (/ -1 (float giulgi)) (car dim13))))
         (setq xv (/ (float (- sangsu13 sangsu10)) (+ giulgi (/ 1 (float giulgi)))))
         (setq yv (+ (* giulgi xv) sangsu10))
         (setq arr13 (list xv yv))
      ))
    )
    (setq dimpntlst (cons dim10 dimpntlst))
    (setq dimpntlst (cons arr13 dimpntlst))
    (setq i (1+ i))
  )
  (setq bubpnt (GetNearPntfromList bubpnt dimpntlst))
  (setq bubcar (car bubpnt))
  (setq bubcadr (cadr bubpnt))
  (if (not (or (= theta 0) (= theta (/ pi 2)) (= theta pi) (= theta (/ (* 3 pi) 2))))
    (progn
      (setq sangsubb (- bubcadr (* giulgi bubcar)))
      (setq bubadd (- bubcadr (* (/ -1 (float giulgi)) bubcar)))
    )
  )
  (setq dir nil)
  (setvar "ORTHOMODE" 0)
  (setq vecpnt (getpoint bubpnt "\n증분방향 지정"))
  (if vecpnt
    (cond
      ((= theta 0) 
       (if (>= (car vecpnt) bubcar)
         (setq dir T)
      ))
      ((= theta (/ pi 2)) 
       (if (>= (cadr vecpnt) bubcadr)
         (setq dir T)
      ))
      ((= theta pi) 
       (if (>= (car vecpnt) bubcar)
         (setq dir T)
      ))
      ((= theta (/ (* 3 pi) 2)) 
       (if (>= (cadr vecpnt) bubcadr)
         (setq dir T)
      ))
      (T 
       (progn
         (setq vecadd (- (cadr vecpnt) (* (/ -1 (float giulgi)) (car vecpnt))))
         (if (>= vecadd bubadd)
           (setq dir T)
         )
      ))
    )
    (setq dir T)
  )
  (setq i 0)
  (setq dimpntlst nil)
  (repeat (sslength dimss)
    (setq dim (ssname dimss i))
    (setq dimdat (entget dim))
    (setq dim10 (cdr (assoc 10 dimdat)))
    (setq dim13 (cdr (assoc 13 dimdat)))
    (cond
      ((= theta 0) 
       (progn 
         (setq arr10 (list (car dim10) bubcadr))
         (setq arr13 (list (car dim13) bubcadr))
      ))
      ((= theta (/ pi 2)) 
       (progn
         (setq arr10 (list bubcar (cadr dim10)))
         (setq arr13 (list bubcar (cadr dim13)))
      ))
      ((= theta pi) 
       (progn 
         (setq arr10 (list (car dim10) bubcadr))
         (setq arr13 (list (car dim13) bubcadr))
      ))
      ((= theta (/ (* 3 pi) 2))
       (progn
         (setq arr10 (list bubcar (cadr dim10)))
         (setq arr13 (list bubcar (cadr dim13)))
      ))
      (T 
       (progn
         (setq sangsu10 (- (cadr dim10) (* (/ -1 (float giulgi)) (car dim10))))
         (setq sangsu13 (- (cadr dim13) (* (/ -1 (float giulgi)) (car dim13))))
         (setq xv (/ (float (- sangsu10 sangsubb)) (+ giulgi (/ 1 (float giulgi)))))
         (setq yv (+ (* giulgi xv) sangsubb))
         (setq arr10 (list xv yv))
         (setq xv (/ (float (- sangsu13 sangsubb)) (+ giulgi (/ 1 (float giulgi)))))
         (setq yv (+ (* giulgi xv) sangsubb))
         (setq arr13 (list xv yv))
      ))
    )
    (setq dimpntlst (cons arr10 dimpntlst))
    (setq dimpntlst (cons arr13 dimpntlst))
    (setq i (1+ i))
  )
  
  (cond
    ((= theta 0) 
     (setq dimpntlst (vl-sort dimpntlst '(lambda (a b) (< (car a) (car b))))
    ))
    ((= theta (/ pi 2)) 
     (setq dimpntlst (vl-sort dimpntlst '(lambda (a b) (< (cadr a) (cadr b))))
    ))
    ((= theta pi) 
     (setq dimpntlst (vl-sort dimpntlst '(lambda (a b) (< (car a) (car b))))
    ))
    ((= theta (/ (* 3 pi) 2)) 
     (setq dimpntlst (vl-sort dimpntlst '(lambda (a b) (< (cadr a) (cadr b))))
    ))
    (T 
     (setq dimpntlst (vl-sort dimpntlst '(lambda (a b) (< (- (cadr a) (* (/ -1 (float giulgi)) (car a))) (- (cadr b) (* (/ -1 (float giulgi)) (car b))))))
    ))
  )

  (setq i 0)
  (setq okdimpntlst nil)
  (setq pnt2 (nth i dimpntlst))
  (if (not (BeSuitPnt bubpnt pnt2 tol))
    (setq okdimpntlst (cons pnt2 okdimpntlst))
  )
  (repeat (1- (length dimpntlst))
    (setq i (1+ i))
    (setq pnt1 pnt2)
    (setq pnt2 (nth i dimpntlst))
    (if (not (or (BeSuitPnt pnt1 pnt2 tol) (BeSuitPnt bubpnt pnt2 tol)))
      (setq okdimpntlst (cons pnt2 okdimpntlst))
    )
  )
  (setq dimpntlst (reverse okdimpntlst))
  (setq i 0)
  (setq lowerpntlst nil)
  (setq upperpntlst nil)
  (repeat (length dimpntlst)
    (setq dimpnt (nth i dimpntlst))
    (cond
      ((= theta 0) 
       (if (< (car dimpnt) bubcar)
         (setq lowerpntlst (cons dimpnt lowerpntlst))
         (setq upperpntlst (cons dimpnt upperpntlst))
      ))
      ((= theta (/ pi 2))
       (if (< (cadr dimpnt) bubcadr)
         (setq lowerpntlst (cons dimpnt lowerpntlst))
         (setq upperpntlst (cons dimpnt upperpntlst))
      ))
      ((= theta pi) 
       (if (< (car dimpnt) bubcar)
         (setq lowerpntlst (cons dimpnt lowerpntlst))
         (setq upperpntlst (cons dimpnt upperpntlst))
      ))
      ((= theta (/ (* 3 pi) 2)) 
       (if (< (cadr dimpnt) bubcadr)
         (setq lowerpntlst (cons dimpnt lowerpntlst))
         (setq upperpntlst (cons dimpnt upperpntlst))
      ))
      (T
       (if (< (- (cadr dimpnt) (* (/ -1 (float giulgi)) (car dimpnt))) bubadd)
         (setq lowerpntlst (cons dimpnt lowerpntlst))
         (setq upperpntlst (cons dimpnt upperpntlst))
      ))
    )
    (setq i (1+ i))
  )
  (setq upperpntlst (reverse upperpntlst))

  (if dir 
    (setq inja T)
    (setq inja nil)
  )
  (setq i 0)
  (repeat (length upperpntlst)
    (setq dimpnt (nth i upperpntlst))
    (setq entl (entlast))
    (command "_COPY" bubss "" bubpnt dimpnt)
    (while (setq entl (entnext entl))
      (ssadd entl DBBss)
      (setq entdat (entget entl))
      (setq kind (cdr (assoc 0 entdat)))
      ;(princ (strcat "\nkind: " kind))
      (cond
        ((= kind "TEXT") 
         (progn
           (setq dat01 (cdr (assoc 1 entdat)))
           (if dat01
             (progn
               (setq new01 (PlusNforString dat01 (1+ i) inja))
               (setq entdat (subst (cons 1 new01) (cons 1 dat01) entdat))
               (entmod entdat)
             )
           )
        ))
        ((= kind "MTEXT") 
         (progn
           (setq dat01 (cdr (assoc 1 entdat)))
           (if dat01
             (progn
               (setq new01 (PlusNforString dat01 (1+ i) inja))
               (setq entdat (subst (cons 1 new01) (cons 1 dat01) entdat))
               (entmod entdat)
             )
           )
        ))
        ((= kind "INSERT") 
         (progn
           (setq vlablk (vlax-ename->vla-object entl))
           (setq attdatlst (LM:vl-getattributevalues vlablk))
           (if attdatlst
             (foreach yoso attdatlst
               (setq yoscar (car yoso))
               (setq yoscdr (cdr yoso))
               (setq newcdr (PlusNforString yoscdr (1+ i) inja))
               ;(princ (strcat "\nnewcdr: " newcdr))
               (LM:vl-setattributevalue vlablk yoscar newcdr)
             )
           )
           (setq vlablk nil)
        ))
      )
    )
    (setq i (1+ i))
  )

  (if dir 
    (setq inja nil)
    (setq inja T)
  )
  (setq i 0)
  (repeat (length lowerpntlst)
    (setq dimpnt (nth i lowerpntlst))
    (setq entl (entlast))
    (command "_COPY" bubss "" bubpnt dimpnt)
    (while (setq entl (entnext entl))
      (ssadd entl DBBss)
      (setq entdat (entget entl))
      (setq kind (cdr (assoc 0 entdat)))
      ;(princ (strcat "\nkind: " kind))
      (cond
        ((= kind "TEXT") 
         (progn
           (setq dat01 (cdr (assoc 1 entdat)))
           (if dat01
             (progn
               (setq new01 (PlusNforString dat01 (1+ i) inja))
               (setq entdat (subst (cons 1 new01) (cons 1 dat01) entdat))
               (entmod entdat)
             )
           )
        ))
        ((= kind "MTEXT") 
         (progn
           (setq dat01 (cdr (assoc 1 entdat)))
           (if dat01
             (progn
               (setq new01 (PlusNforString dat01 (1+ i) inja))
               (setq entdat (subst (cons 1 new01) (cons 1 dat01) entdat))
               (entmod entdat)
             )
           )
        ))
        ((= kind "INSERT") 
         (progn
           (setq vlablk (vlax-ename->vla-object entl))
           (setq attdatlst (LM:vl-getattributevalues vlablk))
           (if attdatlst
             (foreach yoso attdatlst
               (setq yoscar (car yoso))
               (setq yoscdr (cdr yoso))
               (setq newcdr (PlusNforString yoscdr (1+ i) inja))
               ;(princ (strcat "\nnewcdr: " newcdr))
               (LM:vl-setattributevalue vlablk yoscar newcdr)
             )
           )
           (setq vlablk nil)
        ))
      )
    )
    (setq i (1+ i))
  )
  (setq DBBss (cadr (sssetfirst nil DBBss)))
  (princ "\n치수선에 버블정렬 완료")
  (setvar "OSMODE" osm)
  (setvar "ORTHOMODE" otm)
  (setvar "BLIPMODE" blm)
  (setvar "COPYMODE" cpm)
  (if ucsch
    (command "UCS" "P")
  )
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ)
);defun 종료