;=====================================================
;  OLP 폴리선외곽생성
;  만든이 김호영 (@hogiyo95)

;  Outline Polyline
;  직선 구간으로 구성된 닫힌 폴리선들의 외곽을 통합합니다.
;  내부 구멍은 보존하지 않습니다.
;  틈의 폭이 0이면 원래 경계들의 외곽을 통합합니다.
;  틈의 폭이 양수이면 각 경계를 그 절반만큼 확장하고,
;  외곽을 통합한 뒤 같은 거리로 다시 축소합니다.
;  안쪽 오프셋이 실패하면 확장된 경계를 유지합니다.
;  원본 경계 삭제 여부를 선택하고 결과 경계를 선택합니다.
;  필요한 보조함수가 포함되어 공용 리습 없이 실행됩니다.

;  제작: 2026.11.11
;  수정: 2026.11.21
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

;   함수02. LM:Clockwise-p 세 점의 회전 방향 판정 (Lee Mac)
(defun LM:Clockwise-p ( p1 p2 p3 )
    (<  (-  (* (- (car  p2) (car  p1)) (- (cadr p3) (cadr p1)))
            (* (- (cadr p2) (cadr p1)) (- (car  p3) (car  p1)))
        )
        1e-8
    )
);함수02 defun 종료
;-----------------------------------------------------

;   함수03. LM:ConvexHull 볼록껍질 정점리스트 작성 (Lee Mac)
(defun LM:ConvexHull ( lst / ch p0 )
    (cond
        (   (< (length lst) 4) lst)
        (   (setq p0 (car lst))
            (foreach p1 (cdr lst)
                (if (or (< (cadr p1) (cadr p0))
                        (and (equal (cadr p1) (cadr p0) 1e-8) (< (car p1) (car p0)))
                    )
                    (setq p0 p1)
                )
            )
            (setq lst
                (vl-sort lst
                    (function
                        (lambda ( a b / c d )
                            (if (equal (setq c (angle p0 a)) (setq d (angle p0 b)) 1e-8)
                                (< (distance p0 a) (distance p0 b))
                                (< c d)
                            )
                        )
                    )
                )
            )
            (setq ch (list (caddr lst) (cadr lst) (car lst)))
            (foreach pt (cdddr lst)
                (setq ch (cons pt ch))
                (while (and (caddr ch) (LM:Clockwise-p (caddr ch) (cadr ch) pt))
                    (setq ch (cons pt (cddr ch)))
                )
            )
            ch
        )
    )
);함수03 defun 종료
;-----------------------------------------------------

;   함수04. hy_rtos 지정 자릿수로 실수 문자열 변환
(defun hy_rtos (num jari / i baenum fixnum numstr flag)
  (setq flag nil)
  (setq fixnum (fix num))
  (if (= num fixnum)
    (setq numstr (itoa fixnum))
    (if (zerop jari)
      (setq numstr (rtos num 2 jari))
      (progn
        (setq i 0)
        (while (not flag)
          (setq i (1+ i))
          (setq baenum (* num (expt 10 i)))
          (setq fixnum (fix baenum))
          (if (= baenum fixnum)
            (progn
              (setq flag T)
              (setq numstr (rtos num 2 i))
            )
            (if (>= i jari)
              (progn
                (setq flag T)
                (setq numstr (rtos num 2 jari))
              )
            )
          )
        )
      )
    )
  )
  numstr
);함수04 defun 종료
;-----------------------------------------------------

;   함수05. hy_UnionFind 합칠 수 있는 경계의 집합 구성
(defun hy_UnionFind (lst func / hy_Find hy_Union totlen parentarr 
                     i j remlst1 remlst2 grplst rootidx grp)

  (defun hy_Find (parentarr idx / rootidx parentidx)
    (setq rootidx idx)
    (while (>= (vlax-safearray-get-element parentarr rootidx) 0)
      (setq rootidx (vlax-safearray-get-element parentarr rootidx))
    )
    (while (/= idx rootidx)
      (setq parentidx (vlax-safearray-get-element parentarr idx))
      (vlax-safearray-put-element parentarr idx rootidx)
      (setq idx parentidx)
    )
    rootidx
  )

  (defun hy_Union (parentarr idx1 idx2 / rootidx1 rootidx2 tmp)
    (setq rootidx1 (hy_Find parentarr idx1))
    (setq rootidx2 (hy_Find parentarr idx2))
    (if (/= rootidx1 rootidx2)
      (progn
        (if (> (vlax-safearray-get-element parentarr rootidx1)
               (vlax-safearray-get-element parentarr rootidx2))
          (progn
            (setq tmp rootidx1)
            (setq rootidx1 rootidx2) 
            (setq rootidx2 tmp)
          )
        )
        (vlax-safearray-put-element parentarr rootidx1
                                    (+ (vlax-safearray-get-element parentarr rootidx1)
                                       (vlax-safearray-get-element parentarr rootidx2)
                                    )
        )
        (vlax-safearray-put-element parentarr rootidx2 rootidx1)
      )
    )
  )
  
  (setq totlen (length lst))
  (if (> totlen 0)
    (progn
      ; 개별 집합 구성
      (setq parentarr (vlax-make-safearray vlax-vbLong (cons 0 (1- totlen))))
      (setq i 0)
      (repeat totlen
        (vlax-safearray-put-element parentarr i -1)
        (setq i (1+ i))
      )
      ; 집합 병합
      (setq i 0)
      (setq remlst1 lst)
      (while remlst1
        (setq j (1+ i))
        (setq remlst2 (cdr remlst1))
        (while remlst2
          (if (apply func (list (car remlst1) (car remlst2)))
            (hy_Union parentarr i j)
          )
          (setq j (1+ j))
          (setq remlst2 (cdr remlst2))
        )
        (setq i (1+ i))
        (setq remlst1 (cdr remlst1))
      )
      ; 대표 집합 탐색
      (setq i 0)
      (setq grplst nil)
      (foreach yoso lst
        (setq rootidx (hy_Find parentarr i))
        (if (setq grp (assoc rootidx grplst))
          (setq grplst (subst (cons rootidx (cons yoso (cdr grp))) grp grplst))
          (setq grplst (cons (list rootidx yoso) grplst))
        )
        (setq i (1+ i))
      )
      (mapcar '(lambda (x) (reverse (cdr x))) (reverse grplst))
    )
    nil
  )
);함수05 defun 종료
;-----------------------------------------------------

;   함수06. SaigapCheck 두 값 사이의 내부 포함 판정
(defun SaigapCheck (target bnd1 bnd2)
  (or (< bnd1 target bnd2)
      (> bnd1 target bnd2)
  )
);함수06 defun 종료
;-----------------------------------------------------

;   함수07. SaigapCheckwithTol 공차를 적용한 구간 포함 판정
(defun SaigapCheckwithTol (target bnd1 bnd2 tol)
  (if (< bnd1 bnd2)
    (< (- bnd1 tol) target (+ bnd2 tol))
    (> (+ bnd1 tol) target (- bnd2 tol))
  )
);함수07 defun 종료
;-----------------------------------------------------

;   함수08. BeSuitPnt 공차 이내의 동일점 판정
(defun BeSuitPnt (pnt1 pnt2 tol)
  (< (+ (expt (- (car pnt2) (car pnt1)) 2) 
        (expt (- (cadr pnt2) (cadr pnt1)) 2)
     )
     (* tol tol)
  )
);함수08 defun 종료
;-----------------------------------------------------

;   함수09. hy_HapVec2d 2차원 좌표 합 계산
(defun hy_HapVec2d (vec1 vec2)
  (list (+ (car vec1) (car vec2))
        (+ (cadr vec1) (cadr vec2))
  )
);함수09 defun 종료
;-----------------------------------------------------

;   함수10. hy_ChaVec2d 2차원 좌표 차 계산
(defun hy_ChaVec2d (vec1 vec2)
  (list (- (car vec1) (car vec2)) 
        (- (cadr vec1) (cadr vec2))
  )
);함수10 defun 종료
;-----------------------------------------------------

;   함수11. hy_Dot2d 2차원 내적 계산
(defun hy_Dot2d (vec1 vec2)
  (+ (* (car vec1) (car vec2)) 
     (* (cadr vec1) (cadr vec2))
  )
);함수11 defun 종료
;-----------------------------------------------------

;   함수12. hy_Det2d 2차원 행렬식 계산
(defun hy_Det2d (vec1 vec2)
  (- (* (car vec1) (cadr vec2)) 
     (* (car vec2) (cadr vec1))
  )
);함수12 defun 종료
;-----------------------------------------------------

;   함수13. hy_SclVec2d 2차원 좌표 배율 계산
(defun hy_SclVec2d (vec scl)
  (list (* scl (car vec))
        (* scl (cadr vec))
  )
);함수13 defun 종료
;-----------------------------------------------------

;   함수14. CleanVtxwithTol 공차에 따른 정점 정리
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
);함수14 defun 종료
;-----------------------------------------------------

;   함수15. GetOffsetVtxlst 오프셋 객체 생성 및 정점리스트 획득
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

;   함수17. hy_PtInsideEntwithTol 점의 경계 내부 및 경계상 위치 판정
(defun hy_PtInsideEntwithTol (pnt vtxlst tol / ucnt dcnt prvinja nxtinja onlinep 
                              xp yp xmax xmin ymax ymin x2 y2 x3 y3 vtx0 vtx2 vtx3 
                              tmpvtxlst remvtxlst flag tmpvtx xt yt pntvec chavec 
                              det hypsq)
  (setq ucnt 0)
  (setq dcnt 0)
  (setq prvinja 0)
  (setq nxtinja 0)
  (setq xp (car pnt))
  (setq yp (cadr pnt))
  (if (BeSuitPnt (car vtxlst) (last vtxlst) tol)
    (setq vtxlst (cdr vtxlst))
  )
  (setq xmax (+ (apply 'max (mapcar 'car vtxlst)) tol))
  (setq xmin (- (apply 'min (mapcar 'car vtxlst)) tol))
  (setq ymax (+ (apply 'max (mapcar 'cadr vtxlst)) tol))
  (setq ymin (- (apply 'min (mapcar 'cadr vtxlst)) tol))
  
  (if (or (> xp xmax) (< xp xmin) (> yp ymax) (< yp ymin))
    nil
    (progn
      (setq vtx2 (last vtxlst))
      (setq vtx3 (car vtxlst))
      (setq x2 (car vtx2))
      (setq x3 (car vtx3))
      ; 정점리스트 시작점 이동
      (if (= x2 x3)
        (progn
          (setq remvtxlst vtxlst)
          (setq tmpvtxlst nil)
          (setq flag nil)
          (while (and remvtxlst (not flag))
            (setq tmpvtxlst (cons vtx3 tmpvtxlst))
            (setq remvtxlst (cdr remvtxlst))
            (setq x2 x3)
            (setq vtx3 (car remvtxlst))
            (if (and vtx3 (/= x2 (setq x3 (car vtx3))))
              (setq flag T)
            )
          )
          (if (not flag) (setq onlinep T))
          (setq vtxlst (append remvtxlst (reverse tmpvtxlst)))
          (setq vtx2 (last vtxlst))
          (setq y2 (cadr vtx2))
          (setq y3 (cadr vtx3))
        )
        (progn
          (setq y2 (cadr vtx2))
          (setq y3 (cadr vtx3))
        )
      ); 끝: if (= x2 x3)
      ; 교차 횟수 계산
      (if (not onlinep)
        (progn
          (setq vtx0 vtx3)
          (setq tmpvtx nil)
          (if (< x2 x3)
            (setq nxtinja +1)
            (setq nxtinja -1)
          )
        )
      )
      (while (and vtxlst (not onlinep))
        (setq x2 x3)
        (setq y2 y3)
        (setq vtx2 vtx3)
        (setq vtxlst (cdr vtxlst))
        (setq vtx3 (car vtxlst))
        (if (not vtx3)
          (setq vtx3 vtx0)
        )
        (setq x3 (car vtx3))
        (setq y3 (cadr vtx3))
        (if (BeSuitPnt pnt vtx3 tol)
          (setq onlinep T)
        )
        (if (= x2 x3)
          (if (not tmpvtx)
            (progn
              (setq prvinja (- nxtinja))
              (if (and (equal xp x2 tol) (SaigapCheck yp y2 y3))
                (setq onlinep T)
              )
              (setq tmpvtx vtx2)
              (setq xt x2)
              (setq yt y2)
            )
            (if (and (equal xp x2 tol) (SaigapCheck yp y2 y3))
              (setq onlinep T)
            )
          )
          (progn
            (if tmpvtx
              (progn
                (if (< x2 x3)
                  (setq nxtinja +1)
                  (setq nxtinja -1)
                )
                (if (and (= xp xt) (minusp (* prvinja nxtinja)))
                  (if (< yp yt)
                    (setq ucnt (1+ ucnt))
                    (setq dcnt (1+ dcnt))
                  )
                )
                (setq tmpvtx nil)
              )
              (progn
                (setq prvinja (- nxtinja))
                (if (< x2 x3)
                  (setq nxtinja +1)
                  (setq nxtinja -1)
                )
                (if (and (= xp x2) (minusp (* prvinja nxtinja)))
                  (if (< yp y2)
                    (setq ucnt (1+ ucnt))
                    (setq dcnt (1+ dcnt))
                  )
                )
              )
            ); 끝: if tmpvtx
            (if (SaigapCheckwithTol xp x2 x3 tol)
              (progn
                (setq pntvec (hy_ChaVec2d pnt vtx2))
                (setq chavec (hy_ChaVec2d vtx3 vtx2))
                (setq det (hy_Det2d chavec pntvec))
                (setq hypsq (hy_Dot2d chavec chavec))
                (if (and (< (* det det) (* tol tol hypsq))
                         (< 0 (hy_Dot2d chavec pntvec) hypsq)
                    )
                  (setq onlinep T)
                )
                (if (and (not onlinep) (SaigapCheck xp x2 x3))
                  (if (minusp (* det nxtinja))
                    (setq ucnt (1+ ucnt))
                    (setq dcnt (1+ dcnt))
                  )
                )
              )
            ); 끝: if (SaigapCheck xp x2 x3 tol)
          ); 끝: progn
        ); 끝: if (= x2 x3)
      ); 끝: while (and vtxlst (not onlinep))
      ; 판정 결과
      (if onlinep
        1
        (if (or (zerop (rem ucnt 2)) (zerop (rem dcnt 2)))
          nil
          0
        )
      )
    ); 끝: progn
  )
);함수17 defun 종료
;-----------------------------------------------------

;   함수18. L2LInterCheck 두 선분의 내부 교차 판정
(defun L2LInterCheck (pnt1 pnt2 pntprv pntnxt / x1 y1 x2 y2 xp yp xn yn 
                      vec12 vecpn det12p det12n detpn1 detpn2)
  (setq x1 (car pnt1))
  (setq y1 (cadr pnt1))
  (setq x2 (car pnt2))
  (setq y2 (cadr pnt2))
  (setq xp (car pntprv))
  (setq yp (cadr pntprv))
  (setq xn (car pntnxt))
  (setq yn (cadr pntnxt))
  (setq vec12 (list (- x2 x1) (- y2 y1)))
  (setq vecpn (list (- xn xp) (- yn yp)))
  (setq det12p (hy_Det2d vec12 (list (- xp x1) (- yp y1))))
  (setq det12n (hy_Det2d vec12 (list (- xn x1) (- yn y1))))
  (setq detpn1 (hy_Det2d vecpn (list (- x1 xp) (- y1 yp))))
  (setq detpn2 (hy_Det2d vecpn (list (- x2 xp) (- y2 yp))))
  (cond
    ((and (minusp (* det12p det12n)) (minusp (* detpn1 detpn2))) T)
    ((and (zerop det12p) (zerop det12n)) 
     (if (> (abs (car vec12)) (abs (cadr vec12)))
       (< (max (min x1 x2) (min xp xn)) (min (max x1 x2) (max xp xn)))
       (< (max (min y1 y2) (min yp yn)) (min (max y1 y2) (max yp yn)))
    ))
    (T nil)
  )
);함수18 defun 종료
;-----------------------------------------------------

;   함수19. hy_BndOvlapThreshp 경계의 겹침 면적 기준 판정
(defun hy_BndOvlapThreshp (cbvtxlst pcuvtxlst thresh relatp tol /
                           clnvtxlst prvvtx cbhebe xvlstA xvlstB xvlst
                           left right prvpcuvtx gyopnt tmplst
                           threshhebe sigmaovlap remxvlst prvxv nowxv midxv
                           yvdatlstlst yvdatlst glg prvyv nowyv midyv
                           cbyvdatlst pcuyvdatlst remcbyvdatlst rempcuyvdatlst
                           dyvdat uyvdat gijunvtx prvvec nowvec)
  ; 과정01. 중복 정점 제거
  (setq clnvtxlst nil)
  (foreach nowvtx cbvtxlst
    (if (or (not clnvtxlst)
            (not (BeSuitPnt nowvtx (car clnvtxlst) tol))
        )
      (setq clnvtxlst (cons nowvtx clnvtxlst))
    )
  )
  (if (BeSuitPnt (car clnvtxlst) (last clnvtxlst) tol)
    (setq clnvtxlst (cdr clnvtxlst))
  )
  (setq cbvtxlst (reverse clnvtxlst))
  
  ; 과정02. 경계 면적 계산
  (if relatp 
    (progn
      (setq cbhebe 0.0)
      (setq gijunvtx (car cbvtxlst))
      (setq prvvec (hy_ChaVec2d (last cbvtxlst) gijunvtx))
      (foreach yoso cbvtxlst
        (setq nowvec (hy_ChaVec2d yoso gijunvtx))
        (setq cbhebe (+ cbhebe (hy_Det2d prvvec nowvec)))
        (setq prvvec nowvec)
      )
      (setq cbhebe (* 0.5 (abs cbhebe)))
      (setq threshhebe (* thresh cbhebe))
    )
    (setq threshhebe thresh)
  )

  ; 과정03. 분할값 수집
  (setq xvlstA (mapcar 'car cbvtxlst))
  (setq xvlstB (mapcar 'car pcuvtxlst))
  (setq xvlst (append xvlstA xvlstB))
  (setq left (max (apply 'min xvlstA) (apply 'min xvlstB)))
  (setq right (min (apply 'max xvlstA) (apply 'max xvlstB)))

  (if (> right left)
    (progn
      (setq prvvtx (last cbvtxlst))
      (foreach nowvtx cbvtxlst
        (setq prvpcuvtx (last pcuvtxlst))
        (foreach nowpcuvtx pcuvtxlst
          (if (setq gyopnt (inters prvvtx nowvtx prvpcuvtx nowpcuvtx T))
            (setq xvlst (cons (car gyopnt) xvlst))
          )
          (setq prvpcuvtx nowpcuvtx)
        )
        (setq prvvtx nowvtx)
      )
      (setq xvlst (vl-sort xvlst '<))
      (setq tmplst nil)
      (foreach yoso xvlst
        (if (<= left yoso right)
          (setq tmplst (cons yoso tmplst))
        )
      )
      (setq xvlst (reverse tmplst))
    )
    (setq xvlst nil)
  )
  ; 과정04. 내부 구간 획득
  
  (setq sigmaovlap 0.0)
  (setq remxvlst xvlst)
  (while (and (cdr remxvlst) (<= sigmaovlap threshhebe))
    (setq prvxv (car remxvlst))
    (setq nowxv (cadr remxvlst))
    (setq midxv (+ prvxv (* 0.5 (- nowxv prvxv))))
    (setq yvdatlstlst nil)

    (foreach vtxlst (list cbvtxlst pcuvtxlst)
      (setq yvdatlst nil)
      (setq prvvtx (last vtxlst))
      (foreach nowvtx vtxlst
        (if (SaigapCheck midxv (car prvvtx) (car nowvtx))
          (progn
            (setq glg (/ (- (cadr nowvtx) (cadr prvvtx))
                         (float (- (car nowvtx) (car prvvtx)))
                      )
            )
            (setq prvyv (+ (cadr prvvtx)
                           (* glg (- prvxv (car prvvtx)))
                        )
            )
            (setq nowyv (+ (cadr prvvtx)
                           (* glg (- nowxv (car prvvtx)))
                        )
            )
            (setq midyv (+ prvyv (* 0.5 (- nowyv prvyv))))
            (setq yvdatlst (cons (list midyv prvyv nowyv) yvdatlst))
          )
        )
        (setq prvvtx nowvtx)
      )
      (setq yvdatlst
        (vl-sort yvdatlst '(lambda (a b) (< (car a) (car b))))
      )
      (setq yvdatlstlst (cons yvdatlst yvdatlstlst))
    )
    (setq cbyvdatlst (cadr yvdatlstlst))
    (setq pcuyvdatlst (car yvdatlstlst))

    ; 과정05. 겹침 면적 누적
    (setq remcbyvdatlst cbyvdatlst)
    (setq rempcuyvdatlst pcuyvdatlst)
    (while (and (cdr remcbyvdatlst)
                (cdr rempcuyvdatlst)
                (<= sigmaovlap threshhebe)
           )
      (setq dyvdat (if (> (car (car remcbyvdatlst)) (car (car rempcuyvdatlst)))
                     (car remcbyvdatlst)
                     (car rempcuyvdatlst)
                   )
      )
      (setq uyvdat (if (< (car (cadr remcbyvdatlst)) (car (cadr rempcuyvdatlst)))
                      (cadr remcbyvdatlst)
                      (cadr rempcuyvdatlst)
                    )
      )
      (if (> (car uyvdat) (car dyvdat))
        (setq sigmaovlap (+ sigmaovlap (* 0.5 
                                          (- nowxv prvxv)
                                          (+ (max 0.0 (- (cadr uyvdat) (cadr dyvdat)))
                                             (max 0.0 (- (caddr uyvdat) (caddr dyvdat)))
                                          )
                                       )
                         )
        )
      )
      (cond
        ((< (car (cadr remcbyvdatlst)) (car (cadr rempcuyvdatlst)))
         (setq remcbyvdatlst (cddr remcbyvdatlst))
        )
        ((> (car (cadr remcbyvdatlst)) (car (cadr rempcuyvdatlst)))
         (setq rempcuyvdatlst (cddr rempcuyvdatlst))
        )
        (T
         (setq remcbyvdatlst (cddr remcbyvdatlst))
         (setq rempcuyvdatlst (cddr rempcuyvdatlst))
        )
      )
    )
    (setq remxvlst (cdr remxvlst))
  )
  (if relatp
    (> sigmaovlap (max 0.0 (- threshhebe (* tol tol))))
    ( and ( >  sigmaovlap 0.0) (>= sigmaovlap thresh)
  )
) ) ;함수19 defun 종료
;-----------------------------------------------------

;   함수20. hy_Unionablep 두 경계의 합집합 가능 여부 판정
(defun hy_Unionablep (vtxlst1 vtxlst2 tol / unionablep xvlst1 xvlst2 yvlst1 yvlst2
                      vtx1 vtx2 prvvtx nowvtx remvtxlst1 remvtxlst2
                      vec12 vecpn adjvec12 adjvecpn psdovtx1 psdovtx2 tolsq
                      vec1p vec1n hypsq12 det12p det12n dot12p dot12n ovlap)
  (setq tolsq (* tol tol))
  (if (and (> (length vtxlst1) 2) (> (length vtxlst2) 2))
    (progn
      (setq unionablep nil)
      (setq xvlst1 (mapcar 'car vtxlst1))
      (setq xvlst2 (mapcar 'car vtxlst2))
      (setq yvlst1 (mapcar 'cadr vtxlst1))
      (setq yvlst2 (mapcar 'cadr vtxlst2))
      (if (and (< (apply 'min xvlst1) (+ (apply 'max xvlst2) tol))
               (> (+ (apply 'max xvlst1) tol) (apply 'min xvlst2))
               (< (apply 'min yvlst1) (+ (apply 'max yvlst2) tol))
               (> (+ (apply 'max yvlst1) tol) (apply 'min yvlst2))
          )
        (progn
          (setq vtx2 (last vtxlst1))
          (setq remvtxlst1 vtxlst1)
          (while (and remvtxlst1 (not unionablep))
            (setq vtx1 vtx2)
            (setq vtx2 (car remvtxlst1))
            (setq remvtxlst1 (cdr remvtxlst1))
            (setq nowvtx (last vtxlst2))
            (setq vec12 (hy_ChaVec2d vtx2 vtx1))
            (setq hypsq12 (hy_Dot2d vec12 vec12))
            (setq adjvec12 (hy_SclVec2d vec12 (/ (* 0.5 tol) (sqrt hypsq12))))
            (setq psdovtx1 (hy_HapVec2d vtx1 adjvec12))
            (setq psdovtx2 (hy_ChaVec2d vtx2 adjvec12))
            (setq remvtxlst2 vtxlst2)
            (while (and remvtxlst2 (not unionablep))
              (setq prvvtx nowvtx)
              (setq nowvtx (car remvtxlst2))
              (setq vecpn (hy_ChaVec2d nowvtx prvvtx))
              (setq adjvecpn (hy_SclVec2d vecpn (/ (* 0.5 tol) (sqrt (hy_Dot2d vecpn vecpn)))))
              (setq vec1p (hy_ChaVec2d prvvtx vtx1))
              (setq vec1n (hy_ChaVec2d nowvtx vtx1))
              (setq det12p (hy_Det2d vec12 vec1p))
              (setq det12n (hy_Det2d vec12 vec1n))
              (if (and (<= (* det12p det12p) (* tolsq hypsq12))
                       (<= (* det12n det12n) (* tolsq hypsq12))
                  )
                (progn
                  ; 공차 이내의 공유 변
                  (setq dot12p (hy_Dot2d vec12 vec1p))
                  (setq dot12n (hy_Dot2d vec12 vec1n))
                  (setq ovlap (- (min hypsq12 (max dot12p dot12n))
                                 (max 0.0 (min dot12p dot12n))
                              )
                  )
                  (if (and (> ovlap 0.0)
                           (>= (* ovlap ovlap) (* 4 tolsq hypsq12))
                      )
                    (setq unionablep T)
                  )
                )
                (if (L2LInterCheck psdovtx1 psdovtx2
                                  (hy_HapVec2d prvvtx adjvecpn)
                                  (hy_ChaVec2d nowvtx adjvecpn)
                    )
                  (setq unionablep T)
                )
              )
              (setq remvtxlst2 (cdr remvtxlst2))
            )
          )
          (if unionablep
            T
            (hy_BndOvlapThreshp vtxlst1 vtxlst2 (* pi tol tol) nil 0.0)
          )
        )
        nil
      )
    )
    nil
  )
);함수20 defun 종료
;-----------------------------------------------------

;   함수21. hy_OtlVtxLst 두 경계의 통합 외곽 작성
(defun hy_OtlVtxLst (vtxlst1 vtxlst2 cwp tol / tolsq cvhlst sttvtx tmp footer header
                       flag pathreclst1 pathreclst2 opppathset wgtsort vtxA vtxB vtxC vtxD 
                       vtx1 vtx2 vtx3 vtx4 idx1 idx2 remvtxlst1 remvtxlst2 guganlst 
                       vecBC vec23 vecB1 vecB2 vecB3 hypsqBC hypsq23 det detBC1 detBC2 detBC3
                       det23A det23B det23C dotBC2 dotBC3 dot23B dotmin dotmax ovlap
                       wgtmin wgtmax wgtBC wgt23 oppwgt tolBC tol23 jeopmin jeopmax gyopnt 
                       oppdirp bit vecgaji1 vecgaji2 detgaji detgaji1 detgaji2 remvtxlst 
                       prvidx nowidx prvvtx nowvtx len1 len2 otlbnd bndstat idx nowpathrec
                       nowwgt sign gyorec vtx witch hebe1 hebe2 gijunvtx nowvec prvvec
                       veclst1 veclst2 ilchdirp hypsq angsosokpairlst dot23C)
  (setq tolsq (* tol tol))
  (if (not cwp)
    (progn
      (setq vtxlst1 (reverse vtxlst1))
      (setq vtxlst2 (reverse vtxlst2))
    )
  )
  (setq cvhlst (CleanVtxwithTol (LM:ConvexHull (append vtxlst1 vtxlst2)) tol T))
  (setq sttvtx (car cvhlst))
  (if (not (apply 'or (mapcar '(lambda (x) (BeSuitPnt x sttvtx tol)) vtxlst1)))
    (progn
      (setq tmp vtxlst1)
      (setq vtxlst1 vtxlst2)
      (setq vtxlst2 tmp)
    )
  )
  (setq footer nil)
  (setq header vtxlst1)
  (while (not (BeSuitPnt (setq nowvtx (car header)) sttvtx tol))
    (setq footer (cons nowvtx footer))
    (setq header (cdr header))
  )
  (setq vtxlst1 (append (cdr header) (reverse footer) (list nowvtx)))
  
  (setq flag nil)
  (setq pathreclst1 nil)
  (setq opppathset nil)
  (setq wgtsort '(lambda (a b) (< (caddr a) (caddr b))))
  (setq vtxA (cadr (reverse vtxlst1)))
  (setq vtxB (last vtxlst1))
  (setq idx1 0)
  (setq remvtxlst1 vtxlst1)
  (while remvtxlst1
    (setq vtxC (car remvtxlst1))
    (setq vtxD (if (cdr remvtxlst1) (cadr remvtxlst1) (car vtxlst1)))
    (setq guganlst nil)
    (setq vecBC (hy_ChaVec2d vtxC vtxB))
    (setq hypsqBC (hy_Dot2d vecBC vecBC))
    (setq idx2 0)
    (setq vtx1 (cadr (reverse vtxlst2)))
    (setq vtx2 (last vtxlst2))
    (setq remvtxlst2 vtxlst2)
    (while remvtxlst2
      (setq vtx3 (car remvtxlst2))
      (setq vtx4 (if (cdr remvtxlst2) (cadr remvtxlst2) (car vtxlst2)))
      (setq vec23 (hy_ChaVec2d vtx3 vtx2))
      (setq vecB1 (hy_ChaVec2d vtx1 vtxB))
      (setq vecB2 (hy_ChaVec2d vtx2 vtxB))
      (setq vecB3 (hy_ChaVec2d vtx3 vtxB))
      (setq det (float (hy_Det2d vecBC vec23)))
      (setq detBC1 (hy_Det2d vecBC vecB1))
      (setq detBC2 (hy_Det2d vecBC vecB2))
      (setq detBC3 (hy_Det2d vecBC vecB3))
      (setq dotBC2 (hy_Dot2d vecB2 vecBC))
      (setq dotBC3 (hy_Dot2d vecB3 vecBC))
      (setq dotmin (max 0.0 (min dotBC2 dotBC3)))
      (setq dotmax (min hypsqBC (max dotBC2 dotBC3)))
      (setq ovlap (- dotmax dotmin))
      (setq hypsq23 (hy_Dot2d vec23 vec23))
      (setq det23B (hy_Det2d vecB2 vec23))
      (setq dot23B (- (hy_Dot2d vec23 vecB2)))
      (cond
        ; 공유 변
        ((and (<= (* detBC2 detBC2) (* tolsq hypsqBC))
              (<= (* detBC3 detBC3) (* tolsq hypsqBC))
              (> ovlap 0.0)
              (> (* ovlap ovlap) (* tolsq hypsqBC))
         )
         (progn
           (setq wgtmin (/ (float dotmin) hypsqBC))
           (setq wgtmax (/ (float dotmax) hypsqBC))
           (setq jeopmin (hy_HapVec2d vtxB (hy_SclVec2d vecBC wgtmin)))
           (setq jeopmax (hy_HapVec2d vtxB (hy_SclVec2d vecBC wgtmax)))
           (setq oppdirp (minusp (hy_Dot2d vecBC vec23)))
           (setq wgt23 (/ (float (hy_Dot2d (hy_ChaVec2d jeopmax vtx2) vec23)) hypsq23))
           (setq wgt23 (max 0.0 (min 1.0 wgt23)))
           (if oppdirp
             (progn
               (setq gyopnt jeopmin)
               (setq wgtBC wgtmin)
               (setq oppwgt (/ (float (hy_Dot2d (hy_ChaVec2d jeopmin vtx2) vec23)) hypsq23))
               (setq oppwgt (max 0.0 (min 1.0 oppwgt)))
             )
             (progn
               (setq gyopnt jeopmax)
               (setq wgtBC wgtmax)
               (setq oppwgt wgt23)
               (setq vecgaji1 (if (BeSuitPnt jeopmax vtxC tol)
                               (hy_ChaVec2d vtxD vtxC)
                               vecBC
                             )
               )
               (setq vecgaji2 (if (BeSuitPnt jeopmax vtx3 tol)
                               (hy_ChaVec2d vtx4 vtx3)
                               vec23
                             )
               )
               (setq detgaji1 (hy_Det2d vecBC vecgaji1))
               (setq detgaji2 (hy_Det2d vecBC vecgaji2))
               (setq detgaji (hy_Det2d vecgaji1 vecgaji2))
               (setq hypsq (max (hy_Dot2d vecgaji1 vecgaji1) (hy_Dot2d vecgaji2 vecgaji2)))
               (if (<= (* detgaji detgaji) (* tolsq hypsq))
                 (setq detgaji 0.0)
               )
               (cond
                 ((and (minusp detgaji1) (not (minusp detgaji2))) (setq detgaji 1.0))
                 ((and (not (minusp detgaji1)) (minusp detgaji2)) (setq detgaji -1.0))
               )
             )
           )
           (setq bit (cond (oppdirp 3) ((> detgaji 0.0) 2) (T 0)))
           (setq guganlst (cons (list bit gyopnt wgtBC oppwgt idx2) guganlst))
           (setq bit (cond (oppdirp 3) ((< detgaji 0.0) 2) (T 0)))
           (setq opppathset (cons (list idx2 (list bit jeopmax wgt23 wgtmax idx1)) opppathset))
         ))
        ; 공유 정점 - vtxB와 vtx2가 일치
        ((BeSuitPnt vtxB vtx2 tol)
         (progn
           (setq veclst1 (list (hy_ChaVec2d vtxA vtxB) vecBC))
           (setq veclst2 (list (hy_ChaVec2d vtx1 vtx2) vec23))
           (setq ilchdirp nil)
           (foreach vec1 veclst1
             (foreach vec2 veclst2
               (setq det (hy_Det2d vec1 vec2))
               (setq hypsq (max (hy_Dot2d vec1 vec1)
                                (hy_Dot2d vec2 vec2)
                           )
               )
               (if (and (> (hy_Dot2d vec1 vec2) 0.0)
                        (<= (* det det) (* tolsq hypsq))
                   )
                 (setq ilchdirp T)
               )
             )
           )
           (if (not ilchdirp)
             (progn
               (setq angsosokpairlst (append (mapcar '(lambda (x) (list (atan (cadr x) (car x)) 1)) veclst1) 
                                             (mapcar '(lambda (x) (list (atan (cadr x) (car x)) 2)) veclst2)
                                     )
               )
               (setq angsosokpairlst (vl-sort angsosokpairlst '(lambda (a b) (< (car a) (car b)))))
               (if (= (cadr (car angsosokpairlst)) (cadr (caddr angsosokpairlst)))
                 (progn
                   (setq gyopnt vtxB)
                   (setq guganlst
                     (cons (list nil gyopnt 0.0 0.0 idx2) guganlst)
                   )
                   (setq opppathset
                     (cons (list idx2 (list nil gyopnt 0.0 0.0 idx1)) opppathset)
                   )
                 )
               )
             )
           )
        ))
        ; 변 위의 정점 - BC 위의 vtx2
        ((and (<= (* detBC2 detBC2) (* tolsq hypsqBC))
              (<= 0.0 dotBC2)
              (< dotBC2 hypsqBC)
         )
         (if (and (minusp (* detBC1 detBC3))
                  (> (* detBC1 detBC1) (* tolsq hypsqBC))
                  (> (* detBC3 detBC3) (* tolsq hypsqBC))
             )
           (progn
             (setq wgtBC (/ (float dotBC2) hypsqBC))
             (setq gyopnt (hy_HapVec2d vtxB (hy_SclVec2d vecBC wgtBC)))
             (setq guganlst (cons (list nil gyopnt wgtBC 0.0 idx2) guganlst))
             (setq opppathset (cons (list idx2 (list nil gyopnt 0.0 wgtBC idx1)) opppathset))
           )
         )
        )
        ; 변 위의 정점 - 23 위의 vtxB
        ((and (<= (* det23B det23B) (* tolsq hypsq23))
              (<= 0.0 dot23B)
              (< dot23B hypsq23)
         )
         (setq det23A (hy_Det2d vec23 (hy_ChaVec2d vtxA vtx2)))
         (setq det23C (hy_Det2d vec23 (hy_ChaVec2d vtxC vtx2)))
         (if (and (minusp (* det23A det23C))
                  (> (* det23A det23A) (* tolsq hypsq23))
                  (> (* det23C det23C) (* tolsq hypsq23))
             )
           (progn
             (setq wgt23 (/ (float dot23B) hypsq23))
             (setq gyopnt (hy_HapVec2d vtx2 (hy_SclVec2d vec23 wgt23)))
             (setq guganlst (cons (list nil gyopnt 0.0 wgt23 idx2) guganlst))
             (setq opppathset (cons (list idx2 (list nil gyopnt wgt23 0.0 idx1)) opppathset))
           )
         )
        )
        ; 일반 교점
        ((not (zerop det))
         (progn
           (setq wgtBC (/ det23B det))
           (setq wgt23 (/ (- detBC2) det))
           (setq tolBC (/ tol (sqrt hypsqBC)))
           (setq tol23 (/ tol (sqrt hypsq23)))
           (if (and (<= (- tolBC) wgtBC (+ 1.0 tolBC))
                    (<= (- tol23) wgt23 (+ 1.0 tol23))
               )
             (progn
               (setq wgtBC (max 0.0 (min 1.0 wgtBC)))
               (setq gyopnt (hy_HapVec2d vtxB (hy_SclVec2d vecBC wgtBC)))
               (setq det23C (- det23B det))
               (setq dot23C (+ dot23B (hy_Dot2d vecBC vec23)))
               (if (not (or (BeSuitPnt gyopnt vtx3 tol)
                            (BeSuitPnt gyopnt vtxC tol)
                            (and (<= (* detBC3 detBC3) (* tolsq hypsqBC))
                                 (<= 0.0 dotBC3 hypsqBC)
                            )
                            (and (<= (* det23C det23C) (* tolsq hypsq23))
                                 (<= 0.0 dot23C hypsq23)
                            )
                        )
                   )
                 (progn
                   (setq wgt23 (/ (float (hy_Dot2d (hy_ChaVec2d gyopnt vtx2) vec23)) hypsq23))
                   (setq wgt23 (max 0.0 (min 1.0 wgt23)))
                   (setq guganlst (cons (list nil gyopnt wgtBC wgt23 idx2) guganlst))
                   (setq opppathset (cons (list idx2 (list nil gyopnt wgt23 wgtBC idx1)) opppathset))
                 )
               )
             )
           )
        ))
      )
      (setq vtx1 vtx2)
      (setq vtx2 vtx3)
      (setq idx2 (1+ idx2))
      (setq remvtxlst2 (cdr remvtxlst2))
    )
    (if guganlst
      (progn
        (setq guganlst (vl-sort guganlst wgtsort))
        (if (not flag) 
          (setq flag T)
        )
      )
    )
    (setq pathreclst1 (cons (list vtxB vtxC guganlst) pathreclst1))
    (setq vtxA vtxB)
    (setq vtxB vtxC)
    (setq idx1 (1+ idx1))
    (setq remvtxlst1 (cdr remvtxlst1))
  )
  (setq pathreclst1 (reverse pathreclst1))
  
  (if flag 
    (progn
      (setq pathreclst2 nil)
      (setq remvtxlst vtxlst2)
      (setq opppathset (vl-sort opppathset '(lambda (a b) (< (car a) (car b)))))
      (setq guganlst nil)
      (setq prvidx 0)
      (setq prvvtx (last remvtxlst))
      (setq nowvtx (car remvtxlst))
      (setq remvtxlst (cdr remvtxlst))
      (setq nowidx (caar opppathset))
      (while (and (< prvidx nowidx) remvtxlst)
        (setq pathreclst2 (cons (list prvvtx nowvtx nil) pathreclst2))
        (setq prvvtx nowvtx)
        (setq nowvtx (car remvtxlst))
        (setq remvtxlst (cdr remvtxlst))
        (setq prvidx (1+ prvidx))
      )
      (setq guganlst (cons (cadar opppathset) guganlst))
      (foreach yoso (cdr opppathset)
        (setq nowidx (car yoso))
        (while (and (< prvidx nowidx) remvtxlst)
          (if guganlst
            (progn
              (setq guganlst (vl-sort guganlst wgtsort))
              (setq pathreclst2 (cons (list prvvtx nowvtx guganlst) pathreclst2))
              (setq guganlst nil)
            )
            (setq pathreclst2 (cons (list prvvtx nowvtx nil) pathreclst2))
          )
          (setq prvvtx nowvtx)
          (setq nowvtx (car remvtxlst))
          (setq remvtxlst (cdr remvtxlst))
          (setq prvidx (1+ prvidx))
        )
        (setq guganlst (cons (cadr yoso) guganlst))
      )
      (setq nowidx (1- (length vtxlst2)))
      (while (and (< prvidx nowidx) remvtxlst)
        (if guganlst
          (progn
            (setq guganlst (vl-sort guganlst wgtsort))
            (setq pathreclst2 (cons (list prvvtx nowvtx guganlst) pathreclst2))
            (setq guganlst nil)
          )
          (setq pathreclst2 (cons (list prvvtx nowvtx nil) pathreclst2))
        )
        (setq prvvtx nowvtx)
        (setq nowvtx (car remvtxlst))
        (setq remvtxlst (cdr remvtxlst))
        (setq prvidx (1+ prvidx))
      )
      (if guganlst
        (progn
          (setq guganlst (vl-sort guganlst wgtsort))
          (setq pathreclst2 (cons (list prvvtx nowvtx guganlst) pathreclst2))
          (setq guganlst nil)
        )
        (setq pathreclst2 (cons (list prvvtx nowvtx nil) pathreclst2))
      )
      (setq pathreclst2 (reverse pathreclst2))
      ; 경계 추적
      (setq len1 (length pathreclst1))
      (setq len2 (length pathreclst2))
      (setq otlbnd nil)
      (setq bndstat T)
      (setq idx 0)
      (setq nowpathrec (car pathreclst1))
      (setq nowvtx (car nowpathrec))
      (setq nowwgt -1)
      (setq guganlst (caddr nowpathrec))
      (setq sttvtx nowvtx)
      (setq flag nil)
      (while (not flag)
        (setq sign nil)
        (cond
          ((not otlbnd) (setq otlbnd (cons nowvtx otlbnd)))
          ((BeSuitPnt nowvtx (car otlbnd) tol)
           (if (/= nowwgt -1)
             (setq otlbnd (cons nowvtx (cdr otlbnd)))
          ))
          (T (setq otlbnd (cons nowvtx otlbnd)))
        )
        (while (and guganlst (not sign))
          (setq gyorec (car guganlst))
          (setq guganlst (cdr guganlst))
          (setq bit (car gyorec))
          (if (and (> (caddr gyorec) nowwgt)
                   (or (not bit) (= (logand bit 2) 2))
              )
            (progn
              (setq nowvtx (cadr gyorec))
              (setq nowwgt (nth 3 gyorec))
              (setq idx (last gyorec))
              (setq bndstat (not bndstat))
              (setq sign T)
            )
          )
        )
        (if (not sign)
          (progn
            (setq idx (rem (1+ idx) (if bndstat len1 len2)))
            (setq nowwgt -1)
          )
        )
        (setq nowpathrec (nth idx (if bndstat pathreclst1 pathreclst2)))
        (if (not sign)
          (setq nowvtx (car nowpathrec))
        )
        (setq guganlst (caddr nowpathrec))
        (if (and (cdr otlbnd) (BeSuitPnt nowvtx sttvtx tol))
          (setq flag T)
        )
      )
      (if cwp
        (reverse otlbnd)
        otlbnd
      )
    )
    (progn
      (setq remvtxlst vtxlst1)
      (setq vtx (car remvtxlst))
      (setq remvtxlst (cdr remvtxlst))
      (setq witch (hy_PtInsideEntwithTol vtx vtxlst2 tol))
      (while (and (eq witch 1) remvtxlst)
        (setq vtx (car remvtxlst))
        (setq remvtxlst (cdr remvtxlst))
        (setq witch (hy_PtInsideEntwithTol vtx vtxlst2 tol))
      )
      (cond
        ((not witch) 
         (progn
           (setq remvtxlst vtxlst2)
           (setq witch 1)
           (while (and (eq witch 1) remvtxlst)
             (setq witch (hy_PtInsideEntwithTol (car remvtxlst) vtxlst1 tol))
             (setq remvtxlst (cdr remvtxlst))
           )
           (if witch
             (setq otlbnd vtxlst1)
             nil
           )
        ))
        ((zerop witch) (setq otlbnd vtxlst2))
        (T 
         (progn
           (setq hebe1 0)
           (setq gijunvtx (car vtxlst1))
           (setq nowvec (hy_ChaVec2d (last vtxlst1) gijunvtx))
           (foreach yoso vtxlst1
             (setq prvvec nowvec)
             (setq nowvec (hy_ChaVec2d yoso gijunvtx))
             (setq hebe1 (+ hebe1 (hy_Det2d prvvec nowvec)))
           )
           (setq hebe1 (* 0.5 (abs hebe1)))
           (setq hebe2 0)
           (setq gijunvtx (car vtxlst2))
           (setq nowvec (hy_ChaVec2d (last vtxlst2) gijunvtx))
           (foreach yoso vtxlst2
             (setq prvvec nowvec)
             (setq nowvec (hy_ChaVec2d yoso gijunvtx))
             (setq hebe2 (+ hebe2 (hy_Det2d prvvec nowvec)))
           )
           (setq hebe2 (* 0.5 (abs hebe2)))
           (if (> hebe1 hebe2)
             (setq otlbnd vtxlst1)
             (setq otlbnd vtxlst2)
           )
        ))
      )
      (if cwp
        otlbnd
        (reverse otlbnd)
      )
    )
  )
);함수21 defun 종료
;-----------------------------------------------------

;   함수22. hy_OtlVtxLstLst 여러 경계의 통합 외곽 작성
(defun hy_OtlVtxLstLst (vtxlstlst tol / otlbndlst grplst grp otlbnd rembndlst tmplst 
                          res xvlst1 yvlst1 xvlst2 yvlst2 flag)
  (setq otlbndlst nil)
  (setq vtxlstlst (mapcar '(lambda (x) (CleanVtxwithTol (if (BeSuitPnt (car x) (last x) tol) 
                                                          (cdr x) 
                                                          x
                                                        ) 
                                                        tol T
                                       )
                           ) 
                           vtxlstlst
                  )
  )
  (setq grplst (hy_UnionFind vtxlstlst '(lambda (a b) (hy_Unionablep a b tol))))
  (foreach grp grplst
    (setq grp (mapcar '(lambda (x) (if (hy_CounterClockwisep x) (reverse x) x)) grp))
    (setq otlbnd (car grp))
    (setq xvlst1 (mapcar 'car otlbnd))
    (setq yvlst1 (mapcar 'cadr otlbnd))
    (setq flag nil)
    (setq rembndlst (cdr grp))
    (while (and rembndlst (not flag))
      (setq tmplst rembndlst)
      (setq rembndlst nil)
      (foreach bnd tmplst
        (setq xvlst2 (mapcar 'car bnd))
        (setq yvlst2 (mapcar 'cadr bnd))
        (if (and (< (apply 'min xvlst1) (+ (apply 'max xvlst2) tol))
                 (> (+ (apply 'max xvlst1) tol) (apply 'min xvlst2))
                 (< (apply 'min yvlst1) (+ (apply 'max yvlst2) tol))
                 (> (+ (apply 'max yvlst1) tol) (apply 'min yvlst2))
            )
          (if (setq res (hy_OtlVtxLst otlbnd bnd T tol))
            (progn
              (setq otlbnd res)
              (setq xvlst1 (mapcar 'car otlbnd))
              (setq yvlst1 (mapcar 'cadr otlbnd))
            )
            (setq rembndlst (cons bnd rembndlst))
          )
          (setq rembndlst (cons bnd rembndlst))
        )
      )
      (if (= (length tmplst) (length rembndlst))
        (progn
          (princ "\n합치지 못한 경계는 각각 유지합니다.")
          (foreach bnd rembndlst
            (setq otlbndlst (cons bnd otlbndlst))
          )
          (setq flag T)
        )
      )
    )
    (setq otlbndlst (cons otlbnd otlbndlst))
  )
  (reverse otlbndlst)
);함수22 defun 종료
;-----------------------------------------------------

; OLP 메인명령어설정
;-----------------------------------------------------
(defun c:OLP (/ *error* osm blm cmd dym clay claylck doc vlaLAY gap tol ofs delkwd option 
              OLPss delss plss i ent offsetres vtxlst vtxlstlst otlbndlst 
              emcons entl flag entdat dat08 dat62 dat420 dat06 dat48 dat370
              dat430 dat440 dat38 dat39 dat43 dat70 plflag)
  (vl-load-com)
  (setq osm (getvar "OSMODE"))
  (setq blm (getvar "BLIPMODE"))
  (setq cmd (getvar "CMDECHO"))
  (setq dym (getvar "DYNMODE"))
  (setq clay (getvar "CLAYER"))
  (setq claylck nil)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (setq OLPss (ssadd))
  
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*") 
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if (and delss (> (sslength delss) 0)) 
      (command-s "_.ERASE" delss "")
    )
    (if claylck
      (progn
        (setq vlaLAY (vla-get-Layers doc))
        (vla-put-lock (vla-item vlaLAY clay) :vlax-true)
      )
    )
    (setq OLPss (cadr (sssetfirst nil OLPss)))
    (setvar "OSMODE" osm)
    (setvar "BLIPMODE" blm)
    (setvar "DYNMODE" dym)
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ)
  )
  
  (setq plss (ssget "_:L" (list (cons 0 "LWPOLYLINE"))))
  (setvar "CMDECHO" 0)
  (command "UNDO" "BE")
  (setvar "OSMODE" 0) 
  (setvar "BLIPMODE" 0)
  (setvar "DYNMODE" 3)
  (if plss
    (progn
      (if (not oldOLP)
        (setq oldOLP (list 0.5 0.01 "Y"))
      )
      (if (not (caddr oldOLP))
        (setq oldOLP (list (car oldOLP) (cadr oldOLP) "Y"))
      )
      (setq gap (getreal (strcat "\n메울 틈의 폭을 입력해주세요! <" (hy_rtos (car oldOLP) 8) ">:")))
      (if (not gap)
        (setq gap (car oldOLP))
        (setq gap (abs gap))
      )
      (setq tol (getreal (strcat "\n공차를 입력해주세요! <" (hy_rtos (cadr oldOLP) 8) ">:")))
      (if (not tol)
        (setq tol (cadr oldOLP))
        (setq tol (abs tol))
      )
      (setq option (strcat "\n기존 경계를 버리실랍니까? 예(Y)/아니오(N) <" (caddr oldOLP) ">: "))
      (setq delkwd (strcase (getstring option)))
      (if (not (or (= delkwd "Y") (= delkwd "N")))
        (setq delkwd (caddr oldOLP))
      )
      (setq oldOLP (list gap tol delkwd))
      (setq ofs (* 0.5 gap))
      
      (setq vlaLAY (vla-get-Layers doc))
      (if (= (vla-get-lock (vla-item vlaLAY clay)) :vlax-true)
        (progn
          (setq claylck T)
          (vla-put-lock (vla-item vlaLAY clay) :vlax-false)
        )
        (setq claylck nil)
      )
      (setq delss (ssadd))
      (setq vtxlstlst nil)
      (setq flag nil)
      (setq i 0)
      (repeat (sslength plss)
        (setq ent (ssname plss i))
        (setq entdat (entget ent))
        (if (zerop gap)
          (setq vtxlst (GetPolyVtx entdat))
          (progn
            (setq offsetres (GetOffsetVtxlst ent ofs T))
            (setq vtxlst (car offsetres))
          )
        )
        (if (not flag)
          (progn
            (setq dat08 (assoc 8 entdat))
            (setq dat62 (assoc 62 entdat))
            (if (not dat62) 
              (setq dat62 (cons 62 256))
            )
            (setq dat420 (assoc 420 entdat))
            (setq dat06 (assoc 6 entdat))
            (if (not dat06) 
              (setq dat06 (cons 6 "BYLAYER"))
            )
            (setq dat48 (assoc 48 entdat))
            (if (not dat48) 
              (setq dat48 (cons 48 1.0))
            )
            (setq dat370 (assoc 370 entdat))
            (if (not dat370) 
              (setq dat370 (cons 370 -1))
            )
            (setq dat430 (assoc 430 entdat))
            (setq dat440 (assoc 440 entdat))
            (setq dat38 (assoc 38 entdat))
            (setq dat39 (assoc 39 entdat))
            (setq dat43 (assoc 43 entdat))
            (setq dat70 (assoc 70 entdat))
            (if dat70
              (progn
                (setq plflag (- (cdr dat70) (logand (cdr dat70) 1)))
                (setq dat70 (cons 70 (+ 1 plflag)))
              )
              (setq dat70 (cons 70 1))
            )
            (setq flag T)
          )
        )
        (setq vtxlstlst (cons vtxlst vtxlstlst))
        (setq i (1+ i))
      )
      (setq vtxlstlst (reverse vtxlstlst))
      (if (> (sslength delss) 0)
        (command "_.ERASE" delss "")
      )
      (setq delss nil)
      (setq otlbndlst (hy_OtlVtxLstLst vtxlstlst tol))
      (setq delss (ssadd))
      (foreach yoso otlbndlst
        (setq emcons (vl-list* (cons 0 "LWPOLYLINE") 
                               (cons 100 "AcDbEntity")
                               (cons 100 "AcDbPolyline")
                               dat08
                               dat62
                               (if dat420 dat420)
                               dat06
                               dat48
                               dat370
                               (if dat430 dat430)
                               (if dat440 dat440)
                               (cons 90 (length yoso))
                               dat38
                               dat39
                               dat43
                               dat70
                               (mapcar '(lambda (x) (cons 10 x)) yoso)
                     )
        )
        (setq emcons (vl-remove nil emcons))
        (entmake emcons)
        (setq ent (entlast))
        (if (zerop gap)
          (ssadd ent OLPss)
          (progn
            (setq entl (entlast))
            (setq offsetres (GetOffsetVtxlst ent (- ofs) nil))
            (if (entnext entl)
              (progn
                (ssadd ent delss)
                (while (setq entl (entnext entl))
                  (ssadd entl OLPss)
                )
              )
              (progn
                (princ "\n안쪽 오프셋 실패: 확장된 경계를 유지합니다.")
                (ssadd ent OLPss)
              )
            )
          )
        )
      )
      (if (> (sslength delss) 0)
        (command "_.ERASE" delss "")
      )
      (if (= delkwd "Y")
        (command "_.ERASE" plss "")
      )
      (if claylck
        (progn
          (setq vlaLAY (vla-get-Layers doc))
          (vla-put-lock (vla-item vlaLAY clay) :vlax-true)
        )
      )
      (setq OLPss (cadr (sssetfirst nil OLPss)))
    )
  )
  (setvar "OSMODE" osm)
  (setvar "BLIPMODE" blm)
  (setvar "DYNMODE" dym)
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
); defun 종료
