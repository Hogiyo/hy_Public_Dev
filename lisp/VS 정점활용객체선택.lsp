;=====================================================
;  VS 정점활용객체선택
;  만든이 김호영 (@hogiyo95)

;  Vertex Select
;  선택한 객체들의 정점을 활용하여
;  내부객체 또는 걸침객체를 선택합니다.
;  (H) 호마카세: 경계선을 포함하여 내부객체선택
;  (W) 내부객체만
;  (C) 걸침객체도
;  폴리선 정점은 CleanVtxwithTol로 정리합니다.
;  오프셋 결과가 여러 개이면 첫 경계만 사용합니다.
;  생성된 오프셋 객체는 모두 삭제합니다.

;  제작: 2024.12.19
;  업데이트: 2026.11.12
;=====================================================
;-----------------------------------------------------
; 보조함수설정
;-----------------------------------------------------

;   함수01. BeSuitPnt 공차 이내의 동일점 판정
(defun BeSuitPnt (pnt1 pnt2 tol)
  (< (+ (expt (- (car pnt2) (car pnt1)) 2) 
        (expt (- (cadr pnt2) (cadr pnt1)) 2)
     )
     (* tol tol)
  )
);함수01 defun 종료
;-----------------------------------------------------

;   함수02. hy_ChaVec2d 2차원 좌표 차 계산
(defun hy_ChaVec2d (vec1 vec2)
  (list (- (car vec1) (car vec2)) 
        (- (cadr vec1) (cadr vec2))
  )
);함수02 defun 종료
;-----------------------------------------------------

;   함수03. hy_Det2d 2차원 행렬식 계산
(defun hy_Det2d (vec1 vec2)
  (- (* (car vec1) (cadr vec2)) 
     (* (car vec2) (cadr vec1))
  )
);함수03 defun 종료
;-----------------------------------------------------

;   함수04. hy_Dot2d 2차원 내적 계산
(defun hy_Dot2d (vec1 vec2)
  (+ (* (car vec1) (car vec2)) 
     (* (cadr vec1) (cadr vec2))
  )
);함수04 defun 종료
;-----------------------------------------------------

;   함수05. CleanVtxwithTol 공차에 따른 정점 정리
(defun CleanVtxwithTol (drtlst tol closedp / clnlst vtx1 vtx2 vtx3 x2 y2 x3 y3 
                        flag vec12 vec13 hypsq det tolsq)
  (setq tolsq (* tol tol))
  (setq vtx2 (car drtlst))
  (setq drtlst (cdr drtlst))
  (setq vtx3 (car drtlst))
  (setq clnlst nil)
  (setq flag nil)
  (while (and (not flag) drtlst)
    (if (BeSuitPnt vtx2 vtx3 tol)
      (progn
        (setq drtlst (cdr drtlst))
        (setq vtx3 (car drtlst))
      )
      (setq flag T)
    )
  )
  (if vtx2 
    (setq clnlst (cons vtx2 clnlst))
  )
  (while (and vtx3 drtlst)
    (if vtx2 
      (setq vtx1 vtx2)
    )
    (setq vtx2 vtx3)
    (setq flag nil)
    (while (and (not flag) drtlst)
      (if (BeSuitPnt vtx2 vtx3 tol)
        (progn
          (setq drtlst (cdr drtlst))
          (setq vtx3 (car drtlst))
        )
        (setq flag T)
      )
    )
    (setq vec12 (hy_ChaVec2d vtx2 vtx1))
    (setq hypsq 0)
    (while (and vtx3 (<= hypsq tolsq))
      (setq vec13 (hy_ChaVec2d vtx3 vtx1))
      (setq hypsq (hy_Dot2d vec13 vec13))
      (if (<= hypsq tolsq)
        (progn
          (setq drtlst (cdr drtlst))
          (setq vtx3 (car drtlst))
          (setq vtx2 nil)
        )
      )
    )
    (if vtx2
      (if vtx3 
        (progn
          (setq det (hy_Det2d vec13 vec12))
          (if (<= (* det det) (* tolsq hypsq))
            (setq vtx2 nil)
            (setq clnlst (cons vtx2 clnlst))
          )
        )
        (setq clnlst (cons vtx2 clnlst))
      )
    )
  )
  (setq clnlst (reverse clnlst))
  (if closedp
    (repeat 2
      (setq vtx1 (last clnlst))
      (setq flag nil)
      (while (and (cddr clnlst) (not flag))
        (setq vtx2 (car clnlst))
        (setq vtx3 (cadr clnlst))
        (setq vec12 (hy_ChaVec2d vtx2 vtx1))
        (setq vec13 (hy_ChaVec2d vtx3 vtx1))
        (setq hypsq (hy_Dot2d vec13 vec13))
        (setq det (hy_Det2d vec13 vec12))
        (cond
          ((<= hypsq tolsq)
           (setq clnlst (cddr clnlst))
          )
          ((<= (* det det) (* tolsq hypsq))
           (setq clnlst (cdr clnlst))
          )
          (T (setq flag T))
        )
      )
      (setq clnlst (reverse clnlst))
    )
  )
  clnlst
);함수05 defun 종료
;-----------------------------------------------------

;   함수06. GetBBOXpnt 선택 객체들의 외접범위 획득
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
);함수06 defun 종료
;-----------------------------------------------------

;   함수07. GetPolyVtx 폴리선의 정점리스트 획득
(defun GetPolyVtx (EntLst / VLst)
  (setq VLst nil)
  (foreach yoso EntLst
    (if (= (car yoso) 10)
      (setq VLst (cons (cdr yoso) VLst))
    )
  )
  (reverse VLst)
);함수07 defun 종료
;-----------------------------------------------------

;   함수08. hy_CounterClockwisep 정점 순회 방향 판정
(defun hy_CounterClockwisep (vtxlst / vtx1 vtx2 sigmacha ang2 ang1 cha)
  (setq vtx2 (car vtxlst))
  (setq sigmacha 0)
  (setq ang2 nil)
  (foreach yoso (cdr vtxlst)
    (setq vtx1 vtx2)
    (setq vtx2 yoso)
    (if ang2
      (progn
        (setq ang1 ang2)
        (setq ang2 (angle vtx1 vtx2))
        (if (> ang2 pi) (setq ang2 (- ang2 (* 2 pi))))
        (setq cha (- ang2 ang1))
        (if (> cha pi) (setq cha (- cha (* 2 pi))))
        (if (< cha (- pi)) (setq cha (+ cha (* 2 pi))))
        (setq sigmacha (+ sigmacha cha))
      )
      (progn
        (setq ang2 (angle vtx1 vtx2))
        (if (> ang2 pi) (setq ang2 (- ang2 (* 2 pi))))
      )
    )
  )
  (setq vtx1 vtx2)
  (setq vtx2 (car vtxlst))
  (setq ang1 ang2)
  (setq ang2 (angle vtx1 vtx2))
  (if (> ang2 pi) (setq ang2 (- ang2 (* 2 pi))))
  (setq cha (- ang2 ang1))
  (if (> cha pi) (setq cha (- cha (* 2 pi))))
  (if (< cha (- pi)) (setq cha (+ cha (* 2 pi))))
  (setq sigmacha (+ sigmacha cha))
  (if (>= sigmacha 0) T nil)
);함수08 defun 종료
;-----------------------------------------------------

;   함수09. GetOffsetVtxlst 오프셋 정점리스트 획득 및 임시 객체 삭제
(defun GetOffsetVtxlst (ent ofs delp / obj ofsobjarr ofsobjlst vtxlst ofsobj
                        ofsvtxlst ofsvtxlstlst hebe i)
  (setq vtxlst (GetPolyVtx (entget ent)))
  (if (not (hy_CounterClockwisep vtxlst)) 
    (setq ofs (- ofs))
  )
  (setq obj (vlax-ename->vla-object ent))
  (if (and (vlax-property-available-p obj 'Closed)
           (= (vla-get-Closed obj) :vlax-true))
    (progn
      (setq ofsobjarr (vl-catch-all-apply 'vla-Offset (list obj ofs)))
      (if (not (vl-catch-all-error-p ofsobjarr))
        (progn
          (setq ofsobjlst (vlax-safearray->list (vlax-variant-value ofsobjarr)))
          (setq ofsvtxlstlst nil)
          (setq i 0)
          (while ofsobjlst
            (setq ofsobj (car ofsobjlst))
            (setq ofsobjlst (cdr ofsobjlst))
            (setq hebe (vla-get-area ofsobj))
            (setq ofsvtxlst (GetPolyVtx (entget (vlax-vla-object->ename ofsobj))))
            (setq ofsvtxlstlst (cons (list ofsvtxlst hebe i) ofsvtxlstlst))
            (if delp (vla-Delete ofsobj))
            (setq i (1+ i))
          )
          (if (> (length ofsvtxlstlst) 1) 
            (progn
              (setq ofsvtxlstlst (vl-sort (reverse ofsvtxlstlst) '(lambda (a b) (> (cadr a) (cadr b)))))
              (mapcar 'car ofsvtxlstlst)
            )
            (list (caar ofsvtxlstlst))
          )
        )
        (list vtxlst)
      )
    )
    (list vtxlst)
  )
);함수09 defun 종료
;-----------------------------------------------------

;   함수10. GetOldPolyVtx 구형 폴리선의 정점리스트 획득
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
);함수10 defun 종료
;-----------------------------------------------------

;   함수11. GetPolydata DXF 코드별 자료 추출
(defun GetPolydata (EntLst num / datlst)
  (setq datlst nil)
  (foreach yoso EntLst
    (if (= (car yoso) num)
      (setq datlst (cons (cdr yoso) datlst))
    )
  )
  (reverse datlst)
);함수11 defun 종료
;-----------------------------------------------------

;   함수12. lib:IsPtInView 현재 화면 내부의 점 판정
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
);함수12 defun 종료
;-----------------------------------------------------

;   함수13. lib:pt_extents 정점리스트의 외접범위 획득
(defun lib:pt_extents (vlist / tmp)
  (setq tmp (mapcar '(lambda (x) (vl-remove-if 'null x))
                      (mapcar '(lambda (what) 
                                 (mapcar '(lambda (x) (nth what x)) vlist)
                               ) '(0 1 2)
                      )
            )
  )
  (list (mapcar '(lambda(x)(apply 'min x)) tmp)(mapcar '(lambda(x)(apply 'max x)) tmp))
);함수13 defun 종료
;-----------------------------------------------------

;   함수14. lib:Zoom2Lst 정점리스트가 보이도록 화면 조정
(defun lib:Zoom2Lst (vlist / bl tr Lst)
  (setq Lst (lib:pt_extents vlist)
        bl (car Lst) 
        tr (cadr Lst)
  )
  (if (not (and (lib:IsPtInView bl) (lib:IsPtInView tr)))
    (progn
      (command "_.Zoom" "_Window" (trans bl 0 1)(trans tr 0 1) "_.Zoom" "0.95x")
      T
    ) 
    NIL
  )
);함수14 defun 종료
;-----------------------------------------------------

;   함수15. TransVtxlst 정점리스트 좌표계 변환
(defun TransVtxlst (vtxlst j k / i vtx translst)
  (setq i 0)
  (setq translst nil)
  (repeat (length vtxlst)
    (setq vtx (nth i vtxlst))
    (setq translst (cons (trans vtx j k) translst))
    (setq i (1+ i))
  )
  (reverse translst)
);함수15 defun 종료
;-----------------------------------------------------

; VS 명령어설정
;-----------------------------------------------------
(defun c:VS (/ ss lpr tol option kw VSss handlst i j cmd osm clay *error* 
             delss claylck vlaLAY newent offsetres ent entdat kind enthand 
             vtxlst closedp entss innerent hand zpt zh zch)
  (vl-load-com)
  (setq ss (ssget))
  (setq lpr (getvar "LUPREC"))
  (setq tol (/ (float 1) (expt 10 lpr)))
  (setq zpt nil)
  (setq zh nil)
  (setq zch nil)
  (setq cmd (getvar "CMDECHO"))
  (setq osm (getvar "OSMODE"))
  (setq clay (getvar "CLAYER"))
  
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*") 
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar "OSMODE" 0)
    (if delss (command-s "_.ERASE" delss ""))
    (if zch (command-s "_.ZOOM" "C" zpt zh))
    (if claylck
      (vla-put-lock (vla-item vlaLAY clay) :vlax-true)
    )
    (command-s "UNDO" "E")
    (setvar "OSMODE" osm)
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
  (setvar "OSMODE" 0)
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
         (setq closedp (= (logand (cdr (assoc 70 entdat)) 1) 1))
         (if (BeSuitPnt (car vtxlst) (last vtxlst) tol)
           (progn
             (setq vtxlst (reverse (cdr (reverse vtxlst))))
             (setq closedp T)
           )
         )
         (setq vtxlst (CleanVtxwithTol vtxlst tol closedp))
         (if (and closedp (not (BeSuitPnt (car vtxlst) (last vtxlst) tol)))
           (setq vtxlst (cons (last vtxlst) vtxlst))
         )
      ))
      ((= kind "POLYLINE")
       (progn
         (setq vtxlst (GetOldPolyVtx ent))
         (setq closedp (= (logand (cdr (assoc 70 entdat)) 1) 1))
         (if (BeSuitPnt (car vtxlst) (last vtxlst) tol)
           (progn
             (setq vtxlst (reverse (cdr (reverse vtxlst))))
             (setq closedp T)
           )
         )
         (setq vtxlst (CleanVtxwithTol vtxlst tol closedp))
         (if (and closedp (not (BeSuitPnt (car vtxlst) (last vtxlst) tol)))
           (setq vtxlst (cons (last vtxlst) vtxlst))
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
               (setq offsetres (GetOffsetVtxlst newent (* 10 tol) T))
               (setq vtxlst (car offsetres))
               (if (not (BeSuitPnt (car vtxlst) (last vtxlst) tol))
                 (setq vtxlst (cons (last vtxlst) vtxlst))
               )
               (setq vtxlst (TransVtxlst vtxlst 0 1))
               (setq entss (ssget "WP" vtxlst))
             )
             (progn
               (setq offsetres (GetOffsetVtxlst ent (* 10 tol) T))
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
  (setvar "OSMODE" osm)
  (setvar "CMDECHO" cmd)
  (setq VSss (cadr (sssetfirst nil VSss)))
  (princ)
); defun 종료
