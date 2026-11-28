;=====================================================
;  DVC 입면폴리선
;  만든이 김호영 (@hogiyo95)
;
;  Directional Vertex Connect
;  지정한 방향으로 노출된 영역 정점들을 연결합니다.
;  경량폴리선 또는 폴리선을 선택합니다.
;  정점 정리 후 세 개 이상의 정점이 필요합니다.
;  두 점을 지정하여 연결 방향을 정합니다.
;  방향 입력 중 Enter를 누르면 이전 방향을 사용합니다.
;  두 번째 점을 지정하는 동안 연결 결과를 미리 표시합니다.
;  정리된 정점이 200개를 초과하면 근사 미리보기를 사용합니다.
;  방향 확정 후에는 실제 정점 판정으로 최종 결과를 계산합니다.
;  현재 레이어에 열린 2차원 폴리선을 작성합니다.
;  선택한 원본 폴리선은 유지합니다.
;  공차는 0.01로 고정합니다.
;  필요한 보조함수가 포함되어 공용 리습 없이 실행됩니다.
;
;  제작: 2026.11.22
;=====================================================
;-----------------------------------------------------
; 보조함수설정
;-----------------------------------------------------

;   함수01. GetPolyVtx 폴리선의 정점리스트 획득
(defun GetPolyVtx (EntLst / VLst)
  (setq VLst nil)
  (foreach yoso EntLst
    (if (= (car yoso) 10)
      (setq VLst (cons (cdr yoso) VLst))
    )
  )
  (reverse VLst)
);함수01 defun 종료
;-----------------------------------------------------

;   함수02. LM:OLE->ACI OLE 색상을 ACI 색상으로 변환 (Lee Mac)
(defun LM:OLE->ACI ( c )
    (apply 'LM:RGB->ACI (LM:OLE->RGB c))
);함수02 defun 종료
;-----------------------------------------------------

;   함수03. LM:OLE->RGB OLE 색상을 RGB 색상으로 변환 (Lee Mac)
;; OLE -> RGB  -  Lee Mac
;; Args: c - [int] OLE Colour

(defun LM:OLE->RGB ( c )
    (mapcar '(lambda ( x ) (lsh (lsh (fix c) x) -24)) '(24 16 8))
);함수03 defun 종료
;-----------------------------------------------------

;   함수04. LM:RGB->ACI RGB 색상을 ACI 색상으로 변환 (Lee Mac)
;; RGB -> ACI  -  Lee Mac
;; Args: r,g,b - [int] Red, Green, Blue values

(defun LM:RGB->ACI ( r g b / c o )
    (if (setq o (vla-getinterfaceobject (LM:acapp) (strcat "autocad.accmcolor." (substr (getvar 'acadver) 1 2))))
        (progn
            (setq c (vl-catch-all-apply '(lambda ( ) (vla-setrgb o r g b) (vla-get-colorindex o))))
            (vlax-release-object o)
            (if (vl-catch-all-error-p c)
                (prompt (strcat "\nError: " (vl-catch-all-error-message c)))
                c
            )
        )
    )
);함수04 defun 종료
;-----------------------------------------------------

;   함수05. LM:acapp CAD Application 객체 획득 (Lee Mac)
;; Application Object  -  Lee Mac
;; Returns the VLA Application Object

(defun LM:acapp nil
    (eval (list 'defun 'LM:acapp 'nil (vlax-get-acad-object)))
    (LM:acapp)
);함수05 defun 종료
;-----------------------------------------------------

;   함수06. LM:grsnap:snapfunction 마우스 입력용 객체스냅 함수 생성 (Lee Mac)
;; Object Snap for grread: Snap Function  -  Lee Mac
;; Returns: [fun] A function requiring two arguments:
;; p - [lst] UCS Point to be snapped
;; o - [int] Object Snap bit code
;; The returned function returns either the snapped point (displaying an appropriate snap symbol)
;; or the supplied point if the snap failed for the given Object Snap bit code.

(defun LM:grsnap:snapfunction ( )
    (eval
        (list 'lambda '( p o / q )
            (list 'if '(zerop (logand 16384 o))
                (list 'if
                   '(setq q
                        (cdar
                            (vl-sort
                                (vl-remove-if 'null
                                    (mapcar
                                        (function
                                            (lambda ( a / b )
                                                (if (and (= (car a) (logand (car a) o)) (setq b (osnap p (cdr a))))
                                                    (list (distance p b) b (car a))
                                                )
                                            )
                                        )
                                       '(
                                            (0001 . "_end")
                                            (0002 . "_mid")
                                            (0004 . "_cen")
                                            (0008 . "_nod")
                                            (0016 . "_qua")
                                            (0032 . "_int")
                                            (0064 . "_ins")
                                            (0128 . "_per")
                                            (0256 . "_tan")
                                            (0512 . "_nea")
                                            (2048 . "_app")
                                            (8192 . "_par")
                                        )
                                    )
                                )
                               '(lambda ( a b ) (< (car a) (car b)))
                            )
                        )
                    )
                    (list 'LM:grsnap:displaysnap '(car q)
                        (list 'cdr
                            (list 'assoc '(cadr q)
                                (list 'quote
                                    (LM:grsnap:snapsymbols
                                        (atoi (cond ((getenv "AutoSnapSize")) ("5")))
                                    )
                                )
                            )
                        )
                        (LM:OLE->ACI
                            (if (= 1 (getvar 'cvport))
                                (atoi (cond ((getenv "Layout AutoSnap Color")) ("117761")))
                                (atoi (cond ((getenv  "Model AutoSnap Color")) ("104193")))
                            )
                        )
                    )
                )
            )
           '(cond ((car q)) (p))
        )
    )
);함수06 defun 종료
;-----------------------------------------------------

;   함수07. LM:grsnap:displaysnap 객체스냅 표식 표시 (Lee Mac)
;; Object Snap for grread: Display Snap  -  Lee Mac
;; pnt - [lst] UCS point at which to display the symbol
;; lst - [lst] grvecs vector list
;; col - [int] ACI colour for displayed symbol
;; Returns nil

(defun LM:grsnap:displaysnap ( pnt lst col / scl )
    (setq scl (/ (getvar 'viewsize) (cadr (getvar 'screensize)))
          pnt (trans pnt 1 2)
    )
    (grvecs (cons col lst)
        (list
            (list scl 0.0 0.0 (car  pnt))
            (list 0.0 scl 0.0 (cadr pnt))
            (list 0.0 0.0 scl 0.0)
           '(0.0 0.0 0.0 1.0)
        )
    )
);함수07 defun 종료
;-----------------------------------------------------

;   함수08. LM:grsnap:snapsymbols 객체스냅 표식 벡터 목록 작성 (Lee Mac)
;; Object Snap for grread: Snap Symbols  -  Lee Mac
;; p - [int] Size of snap symbol in pixels
;; Returns: [lst] List of vector lists describing each Object Snap symbol

(defun LM:grsnap:snapsymbols ( p / -p -q -r a c i l q r )
    (setq -p (- p) q (1+  p)
          -q (- q) r (+ 2 p)
          -r (- r) i (/ pi 6.0)
           a 0.0
    )
    (repeat 12
        (setq l (cons (list (* r (cos a)) (* r (sin a))) l)
              a (- a i)
        )
    )
    (setq c (apply 'append (mapcar 'list (cons (last l) l) l)))
    (list
        (list 1
            (list -p -p) (list p -p) (list p -p) (list p p) (list p p) (list -p p) (list -p p) (list -p -p)
            (list -q -q) (list q -q) (list q -q) (list q q) (list q q) (list -q q) (list -q q) (list -q -q)
        )
        (list 2
            (list -r -q) (list 0  r) (list 0  r) (list r -q)
            (list -p -p) (list p -p) (list p -p) (list 0  p) (list 0  p) (list -p -p)
            (list -q -q) (list q -q) (list q -q) (list 0  q) (list 0  q) (list -q -q)
        )
        (cons 4 c)
        (vl-list* 8 (list -r -r) (list r r) (list r -r) (list -r r) c)
        (list 16
            (list p 0) (list 0 p) (list 0 p) (list -p 0) (list -p 0) (list 0 -p) (list 0 -p) (list p 0)
            (list q 0) (list 0 q) (list 0 q) (list -q 0) (list -q 0) (list 0 -q) (list 0 -q) (list q 0)
            (list r 0) (list 0 r) (list 0 r) (list -r 0) (list -r 0) (list 0 -r) (list 0 -r) (list r 0)
        )
        (list 32
            (list  r r) (list -r -r) (list  r q) (list -q -r) (list  q r) (list -r -q)
            (list -r r) (list  r -r) (list -q r) (list  r -q) (list -r q) (list  q -r)
        )
        (list 64
            '( 0  1) (list  0  p) (list  0  p) (list -p  p) (list -p  p) (list -p -1) (list -p -1) '( 0 -1)
            '( 0 -1) (list  0 -p) (list  0 -p) (list  p -p) (list  p -p) (list  p  1) (list  p  1) '( 0  1)
            '( 1  2) (list  1  q) (list  1  q) (list -q  q) (list -q  q) (list -q -2) (list -q -2) '(-1 -2)
            '(-1 -2) (list -1 -q) (list -1 -q) (list  q -q) (list  q -q) (list  q  2) (list  q  2) '( 1  2)
        )
        (list 128
            (list (1+ -p) 0) '(0 0) '(0 0) (list 0 (1+ -p))
            (list (1+ -p) 1) '(1 1) '(1 1) (list 1 (1+ -p))
            (list -p q) (list -p -p) (list -p -p) (list q -p)
            (list -q q) (list -q -q) (list -q -q) (list q -q)
        )
        (vl-list* 256 (list -r r)  (list r r) (list -r (1+ r)) (list r (1+ r)) c)
        (list 512
            (list -p -p) (list  p -p) (list -p  p) (list p p) (list -q -q) (list  q -q)
            (list  q -q) (list -q  q) (list -q  q) (list q q) (list  q  q) (list -q -q)
        )
        (list 2048
            (list   -p     -p) (list    p      p) (list   -p      p) (list    p     -p)
            (list (+ p 05) -p) (list (+ p 06) -p) (list (+ p 05) -q) (list (+ p 06) -q)
            (list (+ p 09) -p) (list (+ p 10) -p) (list (+ p 09) -q) (list (+ p 10) -q)
            (list (+ p 13) -p) (list (+ p 14) -p) (list (+ p 13) -q) (list (+ p 14) -q)
            (list -p -p) (list p -p) (list p -p) (list p p) (list p p) (list -p p) (list -p p) (list -p -p)
            (list -q -q) (list q -q) (list q -q) (list q q) (list q q) (list -q q) (list -q q) (list -q -q)
        )
        (list 8192 (list r 1) (list -r -q) (list r 0) (list -r -r) (list r q) (list -r -1) (list r r) (list -r 0))
    )
);함수08 defun 종료
;-----------------------------------------------------

;   함수09. SaigapCheck 두 값 사이의 내부 포함 판정
(defun SaigapCheck (target bnd1 bnd2)
  (or (< bnd1 target bnd2)
      (> bnd1 target bnd2)
  )
);함수09 defun 종료
;-----------------------------------------------------

;   함수10. BeSuitPnt 공차 이내의 동일점 판정
(defun BeSuitPnt (pnt1 pnt2 tol)
  (< (+ (expt (- (car pnt2) (car pnt1)) 2) 
        (expt (- (cadr pnt2) (cadr pnt1)) 2)
     )
     (* tol tol)
  )
);함수10 defun 종료
;-----------------------------------------------------

;   함수11. hy_ChaVec2d 2차원 좌표 차 계산
(defun hy_ChaVec2d (vec1 vec2)
  (list (- (car vec1) (car vec2)) 
        (- (cadr vec1) (cadr vec2))
  )
);함수11 defun 종료
;-----------------------------------------------------

;   함수12. hy_Dot2d 2차원 내적 계산
(defun hy_Dot2d (vec1 vec2)
  (+ (* (car vec1) (car vec2)) 
     (* (cadr vec1) (cadr vec2))
  )
);함수12 defun 종료
;-----------------------------------------------------

;   함수13. hy_Det2d 2차원 행렬식 계산
(defun hy_Det2d (vec1 vec2)
  (- (* (car vec1) (cadr vec2)) 
     (* (car vec2) (cadr vec1))
  )
);함수13 defun 종료
;-----------------------------------------------------

;   함수14. hy_SclVec2d 2차원 좌표 배율 계산
(defun hy_SclVec2d (vec scl)
  (list (* scl (car vec))
        (* scl (cadr vec))
  )
);함수14 defun 종료
;-----------------------------------------------------

;   함수15. CleanVtxwithTol 공차에 따른 정점 정리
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
);함수15 defun 종료
;-----------------------------------------------------

;   함수16. hy_CounterClockwisep 정점 순회 방향 판정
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
);함수16 defun 종료
;-----------------------------------------------------

;   함수17. GetPolyVtx3D 폴리선의 3차원 정점리스트 획득
(defun GetPolyVtx3D (entNm / entdat kind VLst VLarray i xv yv zv)
  (setq entdat (entget entNm))
  (setq VLst nil)
  (setq kind (cdr (assoc 0 entdat)))
  (cond 
    ((= kind "LWPOLYLINE")
     (progn
       (setq zv (cdr (assoc 38 entdat)))
       (setq VLarray 
              (vlax-safearray->list 
                (vlax-variant-value (vlax-get-property (vlax-ename->vla-object entNm) "Coordinates"))
              )
       )
       (setq i 0)
       (repeat (/ (length VLarray) 2)
         (setq xv (nth i VLarray))
         (setq i (1+ i))
         (setq yv (nth i VLarray))
         (setq VLst (cons (list xv yv zv) VLst))
         (setq i (1+ i))
       )
     ))
    ((= kind "POLYLINE")
     (progn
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
         (setq VLst (cons (list xv yv zv) VLst))
         (setq i (1+ i))
       )
     ))
  )
  (reverse VLst)
);함수17 defun 종료
;-----------------------------------------------------

;   함수18. DVC_GetAreaDirVtxLst 지정 방향에 노출된 정점리스트 획득
(defun DVC_GetAreaDirVtxLst (dirvec aptlst tol / costheta sintheta dvtxlst aptlen 
                             i j flag vtx1 vtx2 echtxvB echtyvB echtxv1 echtxv2 
                             dx det remaptlst)
  (setq costheta (hy_Dot2d (list 0 -1) dirvec))
  (setq sintheta (hy_Det2d (list 0 -1) dirvec))
  (setq aptlst (mapcar '(lambda (x) (list (+ (* costheta (car x)) (* sintheta (cadr x)))
                                          (+ (* sintheta -1 (car x)) (* costheta (cadr x)))
                                    )
                        )
                       aptlst
               )
  )
  (setq dvtxlst nil)
  (setq aptlen (length aptlst))
  (setq i 0)
  (foreach vtxB aptlst
    (setq echtxvB (car vtxB))
    (setq echtyvB (cadr vtxB))
    (setq flag nil)
    (setq remaptlst aptlst)
    (setq vtx1 (last remaptlst))
    (setq vtx2 (car remaptlst))
    (setq echtxv1 (car vtx1))
    (setq j 0)
    (while (and remaptlst (not flag))
      (setq remaptlst (cdr remaptlst))
      (setq echtxv2 (car vtx2))
      (if (/= i j)
        (if (equal echtxv2 echtxvB tol)
          (if (< (cadr vtx2) echtyvB)
            (setq flag T)
          )
          (if (and (/= i (1- j))
                   (or (> j 0) (< i (1- aptlen)))
                   (SaigapCheck echtxvB echtxv1 echtxv2)
                   (progn
                     (setq dx (- echtxv2 echtxv1))
                     (setq det (hy_Det2d (hy_ChaVec2d vtx2 vtx1) 
                                         (hy_ChaVec2d vtxB vtx1)
                               )
                     )
                     (if (> dx 0)
                       (> det (* dx tol))
                       (< det (* dx tol))
                     )
                   )   
              )
            (setq flag T)
          )
        )
      )
      (setq vtx1 vtx2)
      (setq echtxv1 echtxv2)
      (setq vtx2 (car remaptlst))
      (setq j (1+ j))
    )
    (if (not flag)
      (setq dvtxlst (cons vtxB dvtxlst))
    )
    (setq i (1+ i))
  )
  (setq dvtxlst (vl-sort (reverse dvtxlst) '(lambda (a b) (< (car a) (car b)))))
  (setq dvtxlst (mapcar '(lambda (x) (list (+ (* costheta (car x)) (* -1 sintheta (cadr x)))
                                           (+ (* sintheta (car x)) (* costheta (cadr x)))
                                     )
                         )
                        dvtxlst
                )
  )
);함수18 defun 종료
;-----------------------------------------------------

;   함수19. DVC_GetPreviewVtxLst 정점이 많은 영역의 근사 미리보기 작성
(defun DVC_GetPreviewVtxLst (dirvec aptlst tol / costheta sintheta echtxv echtyv
                             minxv maxxv minyv leftyv rightyv leftpnt rightpnt dnpnt
                             vecLD vecLR det lensqLD lensqLR cenpnt rad
                             anglst ang1 ang2 delta segnum i dvtxlst)
  (setq costheta (- (cadr dirvec)))
  (setq sintheta (car dirvec))

  ; 회전 좌표계에서 좌측, 우측 및 하부 정점 획득
  (foreach vtx aptlst
    (setq echtxv (+ (* costheta (car vtx)) (* sintheta (cadr vtx))))
    (setq echtyv (- (* costheta (cadr vtx)) (* sintheta (car vtx))))
    (if (or (not leftpnt)
            (< echtxv minxv)
            (and (= echtxv minxv) (< echtyv leftyv))
        )
      (progn
        (setq leftpnt vtx)
        (setq minxv echtxv)
        (setq leftyv echtyv)
      )
    )
    (if (or (not rightpnt)
            (> echtxv maxxv)
            (and (= echtxv maxxv) (< echtyv rightyv))
        )
      (progn
        (setq rightpnt vtx)
        (setq maxxv echtxv)
        (setq rightyv echtyv)
      )
    )
    (if (or (not dnpnt) (< echtyv minyv))
      (progn
        (setq dnpnt vtx)
        (setq minyv echtyv)
      )
    )
  )

  ; 좌우 정점 연결선과 하부 정점 사이의 거리 확인
  (setq vecLD (hy_ChaVec2d dnpnt leftpnt))
  (setq vecLR (hy_ChaVec2d rightpnt leftpnt))
  (setq lensqLR (hy_Dot2d vecLR vecLR))
  (setq det (hy_Det2d vecLD vecLR))
  (if (<= (abs det) (* tol (sqrt lensqLR)))
    (list leftpnt rightpnt)
    (progn
      ; 좌측 정점을 기준으로 원 중심 계산
      (setq lensqLD (hy_Dot2d vecLD vecLD))
      (setq cenpnt
        (list (+ (car leftpnt)
                 (/ (- (* lensqLD (cadr vecLR)) (* lensqLR (cadr vecLD)))
                    (* 2.0 det)
                 )
              )
              (+ (cadr leftpnt)
                 (/ (- (* lensqLR (car vecLD)) (* lensqLD (car vecLR)))
                    (* 2.0 det)
                 )
              )
        )
      )
      (setq rad (distance cenpnt leftpnt))
      (setq anglst
        (mapcar '(lambda (x) (atan (- (cadr x) (cadr cenpnt))
                                   (- (car x) (car cenpnt))
                             )
                 )
                (list leftpnt dnpnt rightpnt)
        )
      )

      ; 각 원호를 15도 이하의 간격으로 분할
      (setq dvtxlst (list leftpnt))
      (setq ang1 (car anglst))
      (foreach endpnt (list dnpnt rightpnt)
        (setq anglst (cdr anglst))
        (setq ang2 (car anglst))
        (setq delta (- ang2 ang1))
        (cond
          ((and (> det 0.0) (< delta 0.0)) (setq delta (+ delta (* 2.0 pi))))
          ((and (< det 0.0) (> delta 0.0)) (setq delta (- delta (* 2.0 pi))))
        )
        (setq segnum (1+ (fix (/ (abs delta) (/ pi 12.0)))))
        (setq delta (/ delta segnum))
        (setq i 1)
        (repeat (1- segnum)
          (setq dvtxlst
            (cons (list (+ (car cenpnt) (* rad (cos (+ ang1 (* i delta)))))
                        (+ (cadr cenpnt) (* rad (sin (+ ang1 (* i delta)))))
                  )
                  dvtxlst
            )
          )
          (setq i (1+ i))
        )
        (setq dvtxlst (cons endpnt dvtxlst))
        (setq ang1 ang2)
      )
      (reverse dvtxlst)
    )
  )
);함수19 defun 종료
;-----------------------------------------------------

;   함수20. DVC_GetDirfromUser 미리보기를 표시하며 연결 방향 입력
(defun DVC_GetDirfromUser (pnt1 aptlst previewp osm tol / grsnap grdat grcode grdone
                           grbase grpnt grvec grlen dirvec dvtxlst prvpnt nxtpnt 
                           grveclst)
  (setq grsnap (LM:grsnap:snapfunction))
  (setq grbase (trans pnt1 0 1))
  (princ "\n방향의 두 번째 점을 지정해주세요! <이전 방향>: ")
  (while (not grdone)
    (setq grdat (grread T 15 0))
    (setq grcode (car grdat))
    (cond
      ((or (= grcode 5) (= grcode 3))
       (redraw)
       (setq grpnt (grsnap (cadr grdat) osm))
       (grdraw grbase grpnt 40 1)
       (setq grvec (hy_ChaVec2d (trans grpnt 1 0) pnt1))
       (setq grlen (sqrt (hy_Dot2d grvec grvec)))
       (if (> grlen tol)
         (progn
           (setq grvec (hy_SclVec2d grvec (/ 1.0 (float grlen))))
           (if (= grcode 3)
             (progn
               (setq dirvec grvec)
               (setq grdone T)
             )
             (progn
               (if previewp
                 (setq dvtxlst (DVC_GetAreaDirVtxLst grvec aptlst tol))
                 (setq dvtxlst (DVC_GetPreviewVtxLst grvec aptlst tol))
               )
               (setq prvpnt nil)
               (setq grveclst nil)
               (foreach yoso dvtxlst
                 (setq nxtpnt (trans yoso 0 1))
                 (if prvpnt
                   (setq grveclst (cons nxtpnt (cons prvpnt grveclst)))
                 )
                 (setq prvpnt nxtpnt)
               )
               (if grveclst
                 (grvecs (cons -3 (reverse grveclst)))
               )
             )
           )
         )
       )
      )
      ((= grcode 2)
       (cond
         ((= (cadr grdat) 13) (setq grdone T))
         ((= (cadr grdat) 27) (exit))
       )
      )
    )
  )
  (redraw)
  dirvec
);함수20 defun 종료
;-----------------------------------------------------

; DVC 메인명령어설정
;-----------------------------------------------------
(defun c:DVC (/ *error* osm cmd blm dym undop tol aptlst str ent entdat kind cwp 
              dat70 pnt1 dirvec vtxlst emcons previewp)
  (vl-load-com)
  (setq osm (getvar "OSMODE"))
  (setq cmd (getvar "CMDECHO"))
  (setq blm (getvar "BLIPMODE"))
  (setq dym (getvar "DYNMODE"))
  (setq undop nil)
  (setq tol 0.01)
  
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if ent 
      (redraw ent 4)
    )
    (redraw)
    (setvar "DYNMODE" dym)
    (setvar "OSMODE" osm)
    (setvar "BLIPMODE" blm)
    (if undop (command-s "UNDO" "E"))
    (setvar "CMDECHO" cmd)
    (princ)
  )

  (setvar "CMDECHO" 0)
  (setvar "OSMODE" 0) 
  (setvar "BLIPMODE" 0)
  (setvar "DYNMODE" 3)
  
  (setq aptlst nil)
  (princ "\n")
  (setq str "입면 폴리선을 작성할 영역 폴리선을 선택해주세요! ")
  (while (not aptlst) 
    (setq ent (car (entsel (strcat "\r" str))))
    (if ent 
      (progn
        (setq entdat (entget ent))
        (setq kind (cdr (assoc 0 entdat)))
        (cond 
          ((= kind "LWPOLYLINE") (setq aptlst (GetPolyVtx entdat)))
          ((= kind "POLYLINE") (setq aptlst (mapcar '(lambda (x) (list (car x) (cadr x))) (GetPolyVtx3D ent))))
          (T (setq str "선택한 객체는 폴리선이 아닙니다. 다시 선택해주세요! "))
        )
      )
    )
    (if aptlst
      (progn
        (if (BeSuitPnt (car aptlst) (last aptlst) tol)
          (setq aptlst (cdr aptlst))
        )
        (setq aptlst (CleanVtxwithTol aptlst tol T))
        (if (< (length aptlst) 3)
          (progn
            (setq str "정점 정리 후 영역으로 볼 수 없습니다. 다른 폴리선을 선택해주세요! ")
            (setq aptlst nil)
          )
        )
      )
    )
  )
  (if (hy_CounterClockwisep aptlst)
    (setq cwp nil)
    (progn
      (setq cwp T)
      (setq aptlst (reverse aptlst))
    )
  )
  (if (= kind "LWPOLYLINE") 
    (setq dat70 (cdr (assoc 70 entdat)))
    (setq dat70 0)
  )
  (if (> (length aptlst) 200)
    (setq previewp nil)
    (setq previewp T)
  )
  
  (redraw ent 3)
  (setq pnt1 nil)
  (setq dirvec nil)
  (if (not oldDVC)
    (setq oldDVC (list 0 -1))
  )
  (setvar "OSMODE" osm)
  (setq pnt1 (getpoint "\n방향의 첫 점을 지정해주세요! <이전 방향>: "))
  (redraw ent 4)
  (if (not pnt1)
    (setq dirvec oldDVC)
    (progn
      (setq pnt1 (trans pnt1 1 0))
      (setq dirvec (DVC_GetDirfromUser pnt1 aptlst previewp osm tol))
      (if dirvec
        (setq oldDVC dirvec)
        (setq dirvec oldDVC)
      )
    )
  )
  (setq vtxlst (DVC_GetAreaDirVtxLst dirvec aptlst tol))
  (princ "\n입면 폴리선 정점 수: ")
  (princ (length vtxlst))
  (if cwp
    (setq vtxlst (reverse vtxlst))
  )
  ;(setq vtxlst (TransVtxLst vtxlst 0 1))
  (command "UNDO" "BE")
  (setq undop T)
  (setq emcons (vl-list* (cons 0 "LWPOLYLINE") 
                         (cons 100 "AcDbEntity")
                         (cons 100 "AcDbPolyline")
                         (cons 8 (getvar "CLAYER"))
                         (cons 90 (length vtxlst))
                         (cons 38 0)
                         (if (zerop (logand dat70 1)) 
                           (cons 70 dat70) 
                           (cons 70 (1- dat70))
                         )
                         (mapcar '(lambda (x) (cons 10 x)) vtxlst)
               )
  )
  (entmake emcons)
  (setvar "DYNMODE" dym)
  (setvar "OSMODE" osm)
  (setvar "BLIPMODE" blm)
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ)
); defun 종료
