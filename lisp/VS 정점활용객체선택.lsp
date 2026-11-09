;=====================================================
;  VS 정점활용객체선택
;  만든이 김호영 (@hogiyo95)

;  Vertex Select
;  선택한 객체들의 정점을 활용하여
;  내부객체 또는 걸침객체를 선택합니다.
;  (H) 호마카세: 경계선을 포함하여 내부객체선택
;  (W) 내부객체만
;  (C) 걸침객체도

;  제작: 2024.12.19
;=====================================================
;   함수01. BeSuitPnt
(defun BeSuitPnt (pnt1 pnt2 tol)
  (< (sqrt (+ (expt (- (car pnt2) (car pnt1)) 2) 
              (expt (- (cadr pnt2) (cadr pnt1)) 2)
           )
     ) 
     tol
  )
);함수01 defun 종료
;-----------------------------------------------------
;   함수02. GetPolydata
(defun GetPolydata (EntLst num / datlst)
  (setq datlst nil)
  (foreach yoso EntLst
    (if (= (car yoso) num)
      (setq datlst (cons (cdr yoso) datlst))
    )
  )
  (reverse datlst)
);함수02 defun 종료
;-----------------------------------------------------
;   함수03. OverkillVtxwithtol
(defun OverkillVtxwithtol (vtxlst tol / clnlst i vtx1 vtx2)
  (setq clnlst nil)
  (setq i 0)
  (setq vtx2 (nth i vtxlst))
  (repeat (length vtxlst)
    (setq i (1+ i))
    (setq vtx1 vtx2)
    (setq vtx2 (nth i vtxlst))
    (if (not vtx2) (setq vtx2 (car vtxlst)))
    (if (not (BeSuitPnt vtx1 vtx2 tol))
      (setq clnlst (cons vtx1 clnlst))
    )
  )
  (reverse clnlst)
);함수03 end of defun
;-----------------------------------------------------
;   함수04. GetOldPolyVtx
(defun GetOldPolyVtx (entNm / entdat VLst VLarray i xv yv zv)
  (setq entdat (entget entNm))
  (setq VLst nil)
  (setq VLarray 
         (vlax-safearray->list 
           (vlax-variant-value (vlax-get-property (vlax-ename->vla-object entNm) "Coordinates"))
         )
  )
  (setq i 0)
  (repeat (/ (length VLarray) 3)
    (setq xv (nth i VLarray))
    (setq i (1+ i))
    (setq yv (nth i VLarray))
    (setq i (1+ i))
    (setq zv (nth i VLarray))
    (setq VLst (cons (list xv yv) VLst))
    (setq i (1+ i))
  )
  (reverse VLst)
);함수04 defun 종료
;-----------------------------------------------------
;   함수05. lib:IsPtInView
(defun lib:IsPtInView (pt / VCTR Y_Len SSZ X_Pix Y_Pix X_Len Lc Uc)
  (setq pt (trans pt 0 1))  
  (setq VCTR (getvar "VIEWCTR") 
        Y_Len (getvar "VIEWSIZE")
        SSZ (getvar "SCREENSIZE")
        X_Pix (car SSZ) 
        Y_Pix (cadr SSZ)
        X_Len (* (/ X_Pix Y_Pix) Y_Len)
        Lc (polar VCTR pi (* 0.5 X_Len))
        Uc (polar Lc 0.0 X_Len)
        Lc (polar Lc (/ (* 3 pi) 2) (* 0.5 Y_Len))
        Uc (polar Uc (/ pi 2) (* 0.5 Y_Len))
  )
  (if (and (> (car pt) (car Lc))(< (car pt) (car Uc))
           (> (cadr pt) (cadr Lc))(< (cadr pt) (cadr Uc))
      )
      T nil
  )
);함수05 defun 종료
;-----------------------------------------------------
;   함수06. lib:pt_extents
(defun  lib:pt_extents (vlist / tmp)
  (setq tmp (mapcar '(lambda (x) (vl-remove-if 'null x))
                      (mapcar '(lambda (what) 
                                 (mapcar '(lambda (x) (nth what x)) vlist)
                               ) '(0 1 2)
                      )
            )
  )
  (list (mapcar '(lambda(x)(apply 'min x)) tmp)(mapcar '(lambda(x)(apply 'max x)) tmp))
);함수06 defun 종료
;-----------------------------------------------------
;   함수07. lib:Zoom2Lst
(defun lib:Zoom2Lst (vlist / bl tr Lst OS)
  (setq Lst (lib:pt_extents vlist)
        bl (car Lst) 
        tr (cadr Lst)
  )
  (if (not (and (lib:IsPtInView bl) (lib:IsPtInView tr)))
    (progn  
      (setq OS (getvar "OSMODE"))
      (setvar "OSMODE" 0)
      (command "_.Zoom" "_Window" (trans bl 0 1)(trans tr 0 1) "_.Zoom" "0.95x")
      (setvar "OSMODE" OS)
      T
    ) 
    NIL
  )
);함수07 defun 종료
;-----------------------------------------------------
;   함수08. GetBBOXpnt
(defun GetBBOXpnt (ss / mostL mostD mostR mostU i ent obj ptld ptru)
  (setq i 0)
  (setq ent (ssname ss i))
  (setq obj (vlax-ename->vla-object ent))
  (vla-getboundingbox obj 'ptld 'ptru)
  (setq ptld (vlax-safearray->list ptld))
  (setq ptru (vlax-safearray->list ptru))
  (setq mostL (car ptld))
  (setq mostD (cadr ptld))
  (setq mostR (car ptru))
  (setq mostU (cadr ptru))
  (setq i (1+ i))
  (repeat (1- (sslength ss))
    (setq ent (ssname ss i))
    (setq obj (vlax-ename->vla-object ent))
    (vla-getboundingbox obj 'ptld 'ptru)
    (setq ptld (vlax-safearray->list ptld))
    (setq ptru (vlax-safearray->list ptru))
    (setq mostL (min mostL (car ptld)))
    (setq mostD (min mostD (cadr ptld)))
    (setq mostR (max mostR (car ptru)))
    (setq mostU (max mostU (cadr ptru)))
    (setq i (1+ i))
  )
  (list (list mostL mostD) (list mostR mostU))
);함수08 defun 종료
;-----------------------------------------------------
;   함수09. ClosedPLWise
(defun ClosedPLWise (VtxLst / p1 p2 i cal ang2 ang1 ang0 cha)
  (setq p2 (car VtxLst))
  (setq i 0)
  (setq cal 0)
  (setq ang2 nil)
  (repeat (1- (length VtxLst))
    (setq i (1+ i))
    (setq p1 p2)
    (setq p2 (nth i VtxLst))  
    (if ang2
      (progn
        (setq ang1 ang2)
        (setq ang2 (angle p1 p2))
        (if (> ang2 pi) (setq ang2 (- ang2 (* 2 pi))))
        (setq cha (- ang2 ang1))
        (if (> cha pi) (setq cha (- cha (* 2 pi))))
        (if (< cha (- pi)) (setq cha (+ cha (* 2 pi))))
        (setq cal (+ cal cha))
      )
      (progn
        (setq ang2 (angle p1 p2))
        (if (> ang2 pi) (setq ang2 (- ang2 (* 2 pi))))
        (setq ang0 ang2)
      )
    )
  )
  (setq p1 p2)
  (setq p2 (car VtxLst))
  (setq ang1 ang2)
  (setq ang2 (angle p1 p2))
  (if (> ang2 pi) (setq ang2 (- ang2 (* 2 pi))))
  (setq cha (- ang2 ang1))
  (if (> cha pi) (setq cha (- cha (* 2 pi))))
  (if (< cha (- pi)) (setq cha (+ cha (* 2 pi))))
  (setq cal (+ cal cha))
  (if (>= cal 0) T nil);반시계 T, 시계 nil
);함수09 defun 종료
;-----------------------------------------------------
;   함수10. GetOffsetVtxlst
(defun GetOffsetVtxlst (ent val / ent obj offsetObj vtxlst)
  (setq vtxlst (GetPolyVtx (entget ent)))
  (if (not (ClosedPLWise vtxlst)) 
    (setq val (- val))
  )
  (setq obj (vlax-ename->vla-object ent))
  (if (and (vlax-property-available-p obj 'Closed)
           (= (vla-get-Closed obj) :vlax-true))
    (progn
      (setq offsetObj (vl-catch-all-apply 'vla-Offset (list obj val)))
      (if (not (vl-catch-all-error-p offsetObj))
        (progn
          (setq vtxlst (GetPolyVtx (entget (entlast))))
          (list vtxlst T)
        )
        (list vtxlst nil)
      )
    )
    (list vtxlst nil)
  )
);함수10 defun 종료
;-----------------------------------------------------
;   함수11. TransVtxlst
(defun TransVtxlst (vtxlst j k / i vtx translst)
  (setq i 0)
  (setq translst nil)
  (repeat (length vtxlst)
    (setq vtx (nth i vtxlst))
    (setq translst (cons (trans vtx j k) translst))
    (setq i (1+ i))
  )
  (reverse translst)
);함수11 defun 종료
;-----------------------------------------------------
; VS 명령어설정
;-----------------------------------------------------
(defun c:VS (/ ss lpr tol option kw VSss handlst i j cmd clay *error* 
             delss claylck vlaLAY newent offsetres ent entdat kind enthand 
             vtxlst closedp entss innerent hand zpt zh zch)
  (setq ss (ssget))
  (setq lpr (getvar "LUPREC"))
  (setq tol (/ (float 1) (expt 10 lpr)))
  (setq zpt nil)
  (setq zh nil)
  (setq zch nil)
  (setq cmd (getvar "CMDECHO"))
  (setq clay (getvar "CLAYER"))
  
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*") 
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if delss (command-s "_.ERASE" delss ""))
    (if zch (command-s "_.ZOOM" "C" zpt zh))
    (if claylck
      (vla-put-lock (vla-item vlaLAY clay) :vlax-true)
    )
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ)
  ); 에러대응 함수설정
  
  (setvar "CMDECHO" 0)
  (command "UNDO" "BE")
  (if (not oldVSkw) (setq oldVSkw "H"))
  (setq option (strcat "\n어떤객체를 선택할까요? [호마카세(H)/내부객체만(W)/걸침객체도(C)] <" oldVSkw ">:"))
  (setq kw (strcase (getstring option)))
  (if (and (/= kw "H") (/= kw "W") (/= kw "C"))
    (setq kw oldVSkw)
  )
  (setq oldVSkw kw)
  (setq VSss (ssadd))
  (setq handlst nil)
  (if (= kw "H")
    (progn
      (setq vlaLAY (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))))
      (if (= (vla-get-lock (vla-item vlaLAY clay)) :vlax-true)
        (progn
          (setq claylck T)
          (vla-put-lock (vla-item vlaLAY clay) :vlax-false)
        )
        (setq claylck nil)
      )
      (setq delss (ssadd))
    )
    (progn
      (setq claylck nil)
      (setq delss nil)
    )
  )
  (setq zpt (getvar "VIEWCTR"))
  (setq zh (getvar "VIEWSIZE"))
  (if ss (setq zch (lib:Zoom2Lst (GetBBOXpnt ss))))
  (setq i 0)
  (repeat (sslength ss)
    (setq ent (ssname ss i))
    (setq entdat (entget ent))
    (setq kind (cdr (assoc 0 entdat)))
    (setq enthand (cdr (assoc 5 entdat)))
    (cond
      ((= kind "LINE") 
       (progn
         (setq vtxlst (list (cdr (assoc 10 entdat)) (cdr (assoc 11 entdat))))
         (setq closedp nil)
      ))
      ((= kind "LWPOLYLINE") 
       (progn
         (setq vtxlst (GetPolydata entdat 10))
         (setq vtxlst (OverkillVtxwithtol vtxlst tol))
         (if (= (cdr (assoc 70 entdat)) 0)
           (if (BeSuitPnt (car vtxlst) (last vtxlst) tol)
             (setq closedp T)
             (setq closedp nil)
           )
           (if (BeSuitPnt (car vtxlst) (last vtxlst) tol)
             (setq closedp T)
             (progn
               (setq closedp T)
               (setq vtxlst (cons (last vtxlst) vtxlst))
             )
           )
         )
      ))
      ((= kind "POLYLINE") 
       (progn
         (setq vtxlst (GetOldPolyVtx ent))
         (setq vtxlst (OverkillVtxwithtol vtxlst tol))
         (if (= (rem (cdr (assoc 70 entdat)) 2) 0)
           (if (BeSuitPnt (car vtxlst) (last vtxlst) tol)
             (setq closedp T)
             (setq closedp nil)
           )
           (if (BeSuitPnt (car vtxlst) (last vtxlst) tol)
             (setq closedp T)
             (progn
               (setq closedp T)
               (setq vtxlst (cons (last vtxlst) vtxlst))
             )
           )
         )
      ))
      ((= kind "HATCH") 
       (progn
         (setq closedp T)
         (setq vtxlst (GetPolydata entdat 11))
         (if (not (BeSuitPnt (car vtxlst) (last vtxlst) tol))
           (setq vtxlst (cons (last vtxlst) vtxlst))
         )
      ))
    )
    (if closedp
      (cond
        ((= kw "H") 
         (progn
           (if (= kind "HATCH")
             (progn
               (setq vtxlst (cdr vtxlst))
               (entmake (vl-list* (cons 0 "LWPOLYLINE")
                                  (cons 100 "AcDbEntity")
                                  (cons 100 "AcDbPolyline")
                                  (cons 90 (length vtxlst))
                                  (cons 70 1)
                                  (mapcar '(lambda (x) (cons 10 x)) vtxlst)
                        )
               )
               (setq newent (entlast))
               (ssadd newent delss)
               (setq offsetres (GetOffsetVtxlst newent (* 10 tol)))
               (if (cadr offsetres)
                 (ssadd (entlast) delss)
               )
               (setq vtxlst (car offsetres))
               (if (not (BeSuitPnt (car vtxlst) (last vtxlst) tol))
                 (setq vtxlst (cons (last vtxlst) vtxlst))
               )
               (setq vtxlst (TransVtxlst vtxlst 0 1))
               (setq entss (ssget "WP" vtxlst))
             )
             (progn
               (setq offsetres (GetOffsetVtxlst ent (* 10 tol)))
               (if (cadr offsetres)
                 (ssadd (entlast) delss)
               )
               (setq vtxlst (car offsetres))
               (if (not (BeSuitPnt (car vtxlst) (last vtxlst) tol))
                 (setq vtxlst (cons (last vtxlst) vtxlst))
               )
               (setq vtxlst (TransVtxlst vtxlst 0 1))
               (setq entss (ssget "WP" vtxlst))
             )
           )
         ))
        ((= kw "W") 
         (progn
           (setq vtxlst (TransVtxlst vtxlst 0 1))
           (setq entss (ssget "WP" vtxlst))
        ))
        ((= kw "C") 
         (progn
           (setq vtxlst (TransVtxlst vtxlst 0 1))
           (setq entss (ssget "CP" vtxlst))
        ))
      )
      (cond
        ((= kw "H") 
         (progn 
           (setq vtxlst (TransVtxlst vtxlst 0 1))
           (setq entss (ssget "F" vtxlst))
        ))
        ((= kw "W") 
         (progn 
           (setq vtxlst (TransVtxlst vtxlst 0 1))
           (setq entss nil)
        ))
        ((= kw "C") 
         (progn 
           (setq vtxlst (TransVtxlst vtxlst 0 1))
           (setq entss (ssget "F" vtxlst))
        ))
      )
    )
    (if entss
      (progn
        (setq j 0)
        (repeat (sslength entss)
          (setq innerent (ssname entss j))
          (setq hand (cdr (assoc 5 (entget innerent))))
          (if (not (member hand handlst))
            (if (/= hand enthand)
              (progn
                (setq handlst (cons hand handlst))
                (ssadd innerent VSss) 
              )
            )
          )
          (setq j (1+ j))
        )
      )
    )
    (setq i (1+ i))
  )
  (if zch (command "_.ZOOM" "C" zpt zh))
  (setq zch nil)
  (if (= kw "H")
    (progn
      (if delss (command "_.ERASE" delss ""))
      (if claylck
        (vla-put-lock (vla-item vlaLAY clay) :vlax-true)
      )
    )
  )
  (if handlst
    (progn
      (cond 
        ((= kw "H") (princ "\n알아서 객체선택완료"))
        ((= kw "W") (princ "\n내부객체 선택완료"))
        ((= kw "C") (princ "\n걸침객체 선택완료"))
      )
    )
    (princ "\n선택된 객체가 없습니다")
  )
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (setq VSss (cadr (sssetfirst nil VSss)))
  (princ)
)