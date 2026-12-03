;=====================================================
;  CNT 등고선보간
;  만든이 김호영 (@hogiyo95)

;  두 개의 등고선 사이에 그럴싸한 가짜등고선을 그려줍니다.
;  두 등고선 선택 후, 구간 분할 수를 입력하시면 됩니다.
;  1999년, 故 장병진 선생님의 'INTCON'을 기반으로 합니다.
;  등고선의 형상 재현성과 연산속도를 크게 개선하였습니다.
;  또한, 사용자의 시스템변수 설정을 유지합니다.
;  'CNT'를 입력하면 작동합니다.

;  제작: 2024.01.08
;  갱신: 2026.12.03
;=====================================================
; 작동과정 (명령창 "CNT" 입력)
  ; 과정01. 사용자로부터 등고선 확보
  ; 과정02. 사용자로부터 구간분할수 확보
  ; 과정03. 두 등고선의 2D정점리스트 확보
  ;         1) 폐합 여부 확인 및 정점열의 방향 정리
  ;         2) 폐합·폐합이면 갑 시작점 기준으로 을 정점열 회전
  ; 과정04. 연산용 자료구조 구축
  ;         1) 정점·엣지 자료 및 버킷 구성
  ;         2) 버킷별 갑·을 자료와 통과정보 저장
  ; 과정05. 각 정점에서 상대등고선에 닿는 최단경로 리스트화
  ;         1) 최근접 정점과 간선 위 수선의 발 경로 검사
  ;         2) 출발점 외에 자기측 등고선과 교차·접촉하는 경로 제외
  ;         3) 버킷별 경로번호 및 경로 좌표·선상위치 저장
  ; 과정06. 정렬된 최단경로리스트의 병합
  ;         1) 갑·을 각각을 기준으로 상대측 경로의 병합
  ;         2) 교차·중첩 경로 별도 보관
  ; 과정07. 구간 분할 수에 따른 새 등고선 생성
  ;         1) 보간 위치에 따른 기준 경로목록 선택
  ;         2) 경로의 시종점 보간 및 등고선 생성
  ; 과정08. 명령이행 고지 및 하이라이트 제거

;-----------------------------------------------------
; 함수설정
;-----------------------------------------------------
;   함수01. SaigapCheck 범위 내의 숫자인지 확인
(defun SaigapCheck (target bnd1 bnd2)
  (or (< bnd1 target bnd2)
      (> bnd1 target bnd2)
  )
);함수01 defun 종료
;-----------------------------------------------------
;   함수02. GetPolyVtx 등고선의 정점리스트 획득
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
;   함수03. hy_HapVec2d 두 2D벡터의 합 계산
(defun hy_HapVec2d (vec1 vec2)
  (list (+ (car vec1) (car vec2))
        (+ (cadr vec1) (cadr vec2))
  )
);함수03 defun 종료
;-----------------------------------------------------
;   함수04. hy_ChaVec2d 두 2D벡터의 차 계산
(defun hy_ChaVec2d (vec1 vec2)
  (list (- (car vec1) (car vec2)) 
        (- (cadr vec1) (cadr vec2))
  )
);함수04 defun 종료
;-----------------------------------------------------
;   함수05. hy_Dot2d 두 2D벡터의 내적 계산
(defun hy_Dot2d (vec1 vec2)
  (+ (* (car vec1) (car vec2)) 
     (* (cadr vec1) (cadr vec2))
  )
);함수05 defun 종료
;-----------------------------------------------------
;   함수06. hy_Det2d 두 2D벡터의 행렬식 계산
(defun hy_Det2d (vec1 vec2)
  (- (* (car vec1) (cadr vec2)) 
     (* (car vec2) (cadr vec1))
  )
);함수06 defun 종료
;-----------------------------------------------------
;   함수07. hy_SclVec2d 2D벡터의 스칼라배 계산
(defun hy_SclVec2d (vec scl)
  (list (* scl (car vec))
        (* scl (cadr vec))
  )
);함수07 defun 종료
;-----------------------------------------------------
;   함수08. hy_CounterClockwisep 정점열의 반시계방향 여부 확인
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
;   함수09. L2LInterCheck 선분과 선분의 교차여부 확인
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
);함수09 defun 종료
;-----------------------------------------------------
;   함수10. BeSuitPnt 두 점의 공차 내 일치 여부 확인
(defun BeSuitPnt (pnt1 pnt2 tol)
  (< (+ (expt (- (car pnt2) (car pnt1)) 2) 
        (expt (- (cadr pnt2) (cadr pnt1)) 2)
     )
     (* tol tol)
  )
);함수10 defun 종료
;-----------------------------------------------------
;   함수11. hy_GetShortPath2VtxLst 정점에서 상대등고선에 닿는 최단경로 확보
(defun hy_GetShortPath2VtxLst (vtx mat bktbitarr totstep matgiri hfbktgiri tol oppp /
                               x0 y0 idx0 pnt0 haengidx0 yeolidx0 haengidxmax haengidxmin 
                               yeolidxmax yeolidxmin vtxpos edgepos ownedgepos oppbit ownbit
                               bkt nowcen dx dy Wdist Edist Sdist Ndist nowmindist flag i j 
                               mindist minhypsq minidx minwgt minpnt bktbit oppvtxlst oppedgelst
                               vec0O hypsq vtxA vecAB vecA0 wgt perppnt expandbit bktjusolst
                               vec01 vecinja haengidx1 yeolidx1 gyop bktcenyv bktcenxv 
                               yvmin yvmax xvmin xvmax bktopenp bktpnt1 bktpnt2 det1 det2
                               remedgelst edge vtxB bktidx bktidxlst ownvtxpos ownvtxlst 
                               vec0A det01A tolsq)
  (setq tolsq (* tol tol))
  (setq x0 (car vtx))
  (setq y0 (cadr vtx))
  (setq idx0 (caddr vtx))
  (setq pnt0 (list x0 y0))
  (setq haengidx0 (fix (/ (+ y0 (* 0.5 matgiri)) (float (* 2 hfbktgiri)))))
  (setq yeolidx0 (fix (/ (+ x0 (* 0.5 matgiri)) (float (* 2 hfbktgiri)))))
  (setq haengidxmax haengidx0)
  (setq haengidxmin haengidx0)
  (setq yeolidxmax yeolidx0)
  (setq yeolidxmin yeolidx0)
  (if oppp
    (progn
      (setq vtxpos 1)
      (setq edgepos 3)
      (setq ownvtxpos 2)
      (setq ownedgepos 4)
      (setq oppbit 1)
      (setq ownbit 2)
    )
    (progn
      (setq vtxpos 2)
      (setq edgepos 4)
      (setq ownvtxpos 1)
      (setq ownedgepos 3)
      (setq oppbit 2)
      (setq ownbit 1)
    )
  )
  (setq bkt (nth yeolidx0 (nth haengidx0 mat)))
  (setq nowcen (car bkt))
  (setq dx (- x0 (car nowcen)))
  (setq dy (- y0 (cadr nowcen)))
  (setq Wdist (+ hfbktgiri dx))
  (setq Edist (- hfbktgiri dx))
  (setq Sdist (+ hfbktgiri dy))
  (setq Ndist (- hfbktgiri dy))
  (setq nowmindist (min Edist Wdist Sdist Ndist))
  (setq flag nil)
  (setq mindist nil)
  (setq minhypsq nil)
  (setq minidx nil)
  (setq minwgt nil)
  (setq bktbit (vlax-safearray-get-element bktbitarr (+ (* haengidx0 totstep) yeolidx0)))
  (if (> (logand bktbit oppbit) 0) 
    (progn
      (setq oppvtxlst (nth vtxpos bkt))
      (foreach yoso oppvtxlst
        (setq vec0O (list (- (car yoso) x0) (- (cadr yoso) y0)))
        (setq hypsq (hy_Dot2d vec0O vec0O))
        (if (or (not minhypsq) (< hypsq minhypsq))
          (progn
            (setq minpnt (list (car yoso) (cadr yoso)))
            (setq minidx (caddr yoso))
            (setq minwgt 0.0)
            (setq minhypsq hypsq)
          )
        )
      )
      (setq oppedgelst (nth edgepos bkt))
      (foreach yoso oppedgelst
        (setq vtxA (car yoso))
        (setq vecAB (cadr yoso))
        (setq vecA0 (hy_ChaVec2d pnt0 vtxA))
        (setq wgt (/ (hy_Dot2d vecA0 vecAB) (float (last yoso))))
        (if (< 0.0 wgt 1.0)
          (progn
            (setq perppnt (hy_HapVec2d vtxA (hy_SclVec2d vecAB wgt)))
            (setq vec0O (hy_ChaVec2d perppnt pnt0))
            (setq hypsq (hy_Dot2d vec0O vec0O))
            (if (or (not minhypsq) (< hypsq minhypsq))
              (progn
                (setq minpnt perppnt)
                (setq minidx (caddr yoso))
                (setq minwgt wgt)
                (setq minhypsq hypsq)
              )
            )
          )
        )
      ); end of foreach
    )
  ); end of if (> (logand bktbit oppbit) 0) 
  (if (and minhypsq (< (setq mindist (sqrt minhypsq)) nowmindist))
    (setq flag T)
  )
  (while (not flag)
    (setq dx (- x0 (car nowcen)))
    (setq dy (- y0 (cadr nowcen)))
    (cond
      ((or (not mindist) (equal dx 0.0 tol) (equal dy 0.0 tol)) 
       (progn
         (setq expandbit 15)
         (setq Edist (+ Edist (* 2 hfbktgiri)))
         (setq Wdist (+ Wdist (* 2 hfbktgiri)))
         (setq Sdist (+ Sdist (* 2 hfbktgiri)))
         (setq Ndist (+ Ndist (* 2 hfbktgiri)))
      ))
      ((and (> dx 0.0) (> dy 0.0)) 
       (progn
         (setq expandbit 9)
         (setq Edist (+ Edist (* 2 hfbktgiri)))
         (setq Ndist (+ Ndist (* 2 hfbktgiri)))
         (setq nowcen (list (+ (car nowcen) hfbktgiri)
                            (+ (cadr nowcen) hfbktgiri)
                      )
         )
      ))
      ((and (< dx 0.0) (> dy 0.0))
       (progn
         (setq expandbit 10)
         (setq Wdist (+ Wdist (* 2 hfbktgiri)))
         (setq Ndist (+ Ndist (* 2 hfbktgiri)))
         (setq nowcen (list (- (car nowcen) hfbktgiri)
                            (+ (cadr nowcen) hfbktgiri)
                      )
         )
      ))
      ((and (> dx 0.0) (< dy 0.0))
       (progn
         (setq expandbit 5)
         (setq Edist (+ Edist (* 2 hfbktgiri)))
         (setq Sdist (+ Sdist (* 2 hfbktgiri)))
         (setq nowcen (list (+ (car nowcen) hfbktgiri)
                            (- (cadr nowcen) hfbktgiri)
                      )
         )
      ))
      (T
       (progn
         (setq expandbit 6)
         (setq Wdist (+ Wdist (* 2 hfbktgiri)))
         (setq Sdist (+ Sdist (* 2 hfbktgiri)))
         (setq nowcen (list (- (car nowcen) hfbktgiri)
                            (- (cadr nowcen) hfbktgiri)
                      )
         )
      ))
    ); end of cond
    (setq nowmindist (min Edist Wdist Sdist Ndist))
    (setq bktjusolst nil)
    (if (> (logand expandbit 1) 0)
      (progn
        (setq i haengidxmin)
        (repeat (1+ (- haengidxmax haengidxmin))
          (setq bktjusolst (cons (list i (1+ yeolidxmax)) bktjusolst))
          (setq i (1+ i))
        )
      )
    )
    (if (> (logand expandbit 2) 0)
      (progn
        (setq i haengidxmin)
        (repeat (1+ (- haengidxmax haengidxmin))
          (setq bktjusolst (cons (list i (1- yeolidxmin)) bktjusolst))
          (setq i (1+ i))
        )
      )
    )
    (if (> (logand expandbit 4) 0)
      (progn
        (setq j yeolidxmin)
        (repeat (1+ (- yeolidxmax yeolidxmin))
          (setq bktjusolst (cons (list (1- haengidxmin) j) bktjusolst))
          (setq j (1+ j))
        )
      )
    )
    (if (> (logand expandbit 8) 0)
      (progn
        (setq j yeolidxmin)
        (repeat (1+ (- yeolidxmax yeolidxmin))
          (setq bktjusolst (cons (list (1+ haengidxmax) j) bktjusolst))
          (setq j (1+ j))
        )
      )
    )
    (if (= (logand expandbit 5) 5)
      (setq bktjusolst (cons (list (1- haengidxmin) (1+ yeolidxmax)) bktjusolst))
    )
    (if (= (logand expandbit 6) 6)
      (setq bktjusolst (cons (list (1- haengidxmin) (1- yeolidxmin)) bktjusolst))
    )
    (if (= (logand expandbit 9) 9)
      (setq bktjusolst (cons (list (1+ haengidxmax) (1+ yeolidxmax)) bktjusolst))
    )
    (if (= (logand expandbit 10) 10)
      (setq bktjusolst (cons (list (1+ haengidxmax) (1- yeolidxmin)) bktjusolst))
    )
    (setq bktjusolst (reverse bktjusolst))
    (foreach bktjuso bktjusolst
      (setq i (car bktjuso))
      (setq j (cadr bktjuso))
      (if (and (< -1 i totstep)
               (< -1 j totstep)
               (> (logand (vlax-safearray-get-element bktbitarr (+ (* i totstep) j)) oppbit) 0)
          )
        (progn
          (setq bkt (nth j (nth i mat)))
          (setq oppvtxlst (nth vtxpos bkt))
          (foreach yoso oppvtxlst
            (setq vec0O (list (- (car yoso) x0) (- (cadr yoso) y0)))
            (setq hypsq (hy_Dot2d vec0O vec0O))
            (if (or (not minhypsq) (< hypsq minhypsq))
              (progn
                (setq minpnt (list (car yoso) (cadr yoso)))
                (setq minidx (caddr yoso))
                (setq minwgt 0.0)
                (setq minhypsq hypsq)
              )
            )
          )
          (setq oppedgelst (nth edgepos bkt))
          (foreach yoso oppedgelst
            (setq vtxA (car yoso))
            (setq vecAB (cadr yoso))
            (setq vecA0 (hy_ChaVec2d pnt0 vtxA))
            (setq wgt (/ (hy_Dot2d vecA0 vecAB) (float (last yoso))))
            (if (< 0.0 wgt 1.0)
              (progn
                (setq perppnt (hy_HapVec2d vtxA (hy_SclVec2d vecAB wgt)))
                (setq vec0O (hy_ChaVec2d perppnt pnt0))
                (setq hypsq (hy_Dot2d vec0O vec0O))
                (if (or (not minhypsq) (< hypsq minhypsq))
                  (progn
                    (setq minpnt perppnt)
                    (setq minidx (caddr yoso))
                    (setq minwgt wgt)
                    (setq minhypsq hypsq)
                  )
                )
              )
            )
          ); end of foreach
        )
      )
    ); end of foreach
    (if (and minhypsq (< (setq mindist (sqrt minhypsq)) nowmindist))
      (setq flag T)
    )
    (if (> (logand expandbit 1) 0)
      (setq yeolidxmax (1+ yeolidxmax))
    )
    (if (> (logand expandbit 2) 0)
      (setq yeolidxmin (1- yeolidxmin))
    )
    (if (> (logand expandbit 4) 0)
      (setq haengidxmin (1- haengidxmin))
    )
    (if (> (logand expandbit 8) 0)
      (setq haengidxmax (1+ haengidxmax))
    )
    (if (and (< yeolidxmin 0 (1- totstep) yeolidxmax)
             (< haengidxmin 0 (1- totstep) haengidxmax)
        )
      (setq flag T)
    )
  ); end of while (not flag)
  (if mindist
    (progn
      (setq vec01 (hy_ChaVec2d minpnt pnt0))
      (setq vecinja (* (car vec01) (cadr vec01)))
      (setq haengidx1 (fix (/ (+ (cadr minpnt) (* 0.5 matgiri)) (float (* 2 hfbktgiri)))))
      (setq yeolidx1 (fix (/ (+ (car minpnt) (* 0.5 matgiri)) (float (* 2 hfbktgiri)))))
      (setq haengidxmin (min haengidx0 haengidx1))
      (setq haengidxmax (max haengidx0 haengidx1))
      (setq yeolidxmin (min yeolidx0 yeolidx1))
      (setq yeolidxmax (max yeolidx0 yeolidx1))
      (setq bktidxlst nil)
      (setq gyop nil)
      (setq i haengidxmin)
      (while (and (not gyop) (<= i haengidxmax))
        (setq bktcenyv (* (+ i (* 0.5 (- 1 totstep))) (* 2 hfbktgiri)))
        (setq yvmin (- bktcenyv hfbktgiri))
        (setq yvmax (+ bktcenyv hfbktgiri))
        (setq j yeolidxmin)
        (while (and (not gyop) (<= j yeolidxmax))
          (setq bktcenxv (* (+ j (* 0.5 (- 1 totstep))) (* 2 hfbktgiri)))
          (setq bktidx (+ (* i totstep) j))
          (setq xvmin (- bktcenxv hfbktgiri))
          (setq xvmax (+ bktcenxv hfbktgiri))
          (setq bktopenp nil)
          (cond
            ((zerop vecinja) (setq bktopenp T))
            ((minusp vecinja)
             (progn
               (setq bktpnt1 (list xvmin yvmin))
               (setq bktpnt2 (list xvmax yvmax))
               (setq det1 (hy_Det2d vec01 (hy_ChaVec2d bktpnt1 pnt0)))
               (setq det2 (hy_Det2d vec01 (hy_ChaVec2d bktpnt2 pnt0)))
               (if (or (minusp (* det1 det2)) (zerop det1))
                 (setq bktopenp T)
               )
             )
            )
            (T
             (progn
               (setq bktpnt1 (list xvmin yvmax))
               (setq bktpnt2 (list xvmax yvmin))
               (setq det1 (hy_Det2d vec01 (hy_ChaVec2d bktpnt1 pnt0)))
               (setq det2 (hy_Det2d vec01 (hy_ChaVec2d bktpnt2 pnt0)))
               (if (minusp (* det1 det2))
                 (setq bktopenp T)
               )
             )
            )
          ); end of cond
          (if (or bktopenp (zerop det1) (zerop det2))
            (progn
              (setq bktidxlst (cons bktidx bktidxlst))
              (setq bktbit (vlax-safearray-get-element bktbitarr bktidx))
              (if (> (logand bktbit ownbit) 0)
                (progn
                  (setq bkt (nth j (nth i mat)))
                  (setq ownvtxlst (nth ownvtxpos bkt))
                  (while (and ownvtxlst (not gyop))
                    (setq vtxA (car ownvtxlst))
                    (setq vec0A (hy_ChaVec2d vtxA pnt0))
                    (setq det01A (hy_Det2d vec01 vec0A))
                    (setq gyop (and (<= (* det01A det01A) tolsq)
                                    (< 0.0 (hy_Dot2d vec01 vec0A) minhypsq)
                               )
                    )
                    (setq ownvtxlst (cdr ownvtxlst))
                  )
                  (setq remedgelst (nth ownedgepos bkt))
                  (while (and remedgelst (not gyop))
                    (setq edge (car remedgelst))
                    (setq vtxA (car edge))
                    (setq vtxB (hy_HapVec2d vtxA (cadr edge)))
                    (if (L2LInterCheck pnt0 minpnt vtxA vtxB)
                      (setq gyop T)
                    )
                    (setq remedgelst (cdr remedgelst))
                  )
                )
              )
            )
          ); end of if bktopenp
          (setq j (1+ j))
        ); end of while
        (setq i (1+ i))
      ); end of while (and (not gyop) (<= i haengidxmax))
      (if (not gyop)
        (if oppp
          (list minidx idx0 minwgt 0.0 minpnt pnt0 minhypsq bktidxlst)
          (list idx0 minidx 0.0 minwgt pnt0 minpnt minhypsq bktidxlst)
        )
        nil
      )
    )
    (progn
      (princ "\nWow! 어떻게 된 케이스인지 보고좀 해주세요. hogiyo95@gmail.com")
      nil
    )
  ); end of if mindist
);함수11 defun 종료
;-----------------------------------------------------
;   함수12. hy_GetBestConnect 누적평가값이 최소인 후보 조합 선택
(defun hy_GetBestConnect (huboreclstlst closedp / cheothuboreclst cheothuboidxlst i
                          leastsigmajisu bestrec cheothuborec prvreclst nowreclst
                          leastprvsigmajisu selprvrec sigmajisu besthuboidxlst)
  (if huboreclstlst
    (progn
      (setq cheothuboreclst (car huboreclstlst))
      (setq cheothuboidxlst (list 0))
      (if closedp
        (progn
          (setq cheothuboidxlst nil)
          (setq i 0)
          (repeat (length cheothuboreclst)
            (setq cheothuboidxlst (cons i cheothuboidxlst))
            (setq i (1+ i))
          )
          (setq cheothuboidxlst (reverse cheothuboidxlst))
        )
      )
      (setq leastsigmajisu nil)
      (setq bestrec nil)
      ; 선택자료: (누적평가값 후보번호 이전선택자료)
      (foreach cheothuboidx cheothuboidxlst
        (setq prvreclst nil)
        (setq cheothuborec (nth cheothuboidx cheothuboreclst))
        (if closedp
          (setq prvreclst (list (list (car cheothuborec) cheothuboidx nil)))
          (progn
            (setq i 0)
            (foreach huborec cheothuboreclst
              (setq prvreclst (cons (list (car huborec) i nil) prvreclst))
              (setq i (1+ i))
            )
            (setq prvreclst (reverse prvreclst))
          )
        )
        (foreach huboreclst (cdr huboreclstlst)
          (setq nowreclst nil)
          (setq i 0)
          (foreach huborec huboreclst
            (setq leastprvsigmajisu nil)
            (setq selprvrec nil)
            (foreach prvrec prvreclst
              (setq sigmajisu (+ (car prvrec)
                                 (car huborec)
                                 (nth (cadr prvrec) (cadr huborec))
                              )
              )
              (if (or (not leastprvsigmajisu) (< sigmajisu leastprvsigmajisu))
                (progn
                  (setq leastprvsigmajisu sigmajisu)
                  (setq selprvrec prvrec)
                )
              )
            )
            (setq nowreclst (cons (list leastprvsigmajisu i selprvrec) nowreclst))
            (setq i (1+ i))
          )
          (setq prvreclst (reverse nowreclst))
        )
        (foreach rec prvreclst
          (setq sigmajisu (car rec))
          (if closedp
            (setq sigmajisu (+ sigmajisu (nth (cadr rec) (cadr cheothuborec))))
          )
          (if (or (not leastsigmajisu) (< sigmajisu leastsigmajisu))
            (progn
              (setq leastsigmajisu sigmajisu)
              (setq bestrec rec)
            )
          )
        )
      )
      (setq besthuboidxlst nil)
      (while bestrec
        (setq besthuboidxlst (cons (cadr bestrec) besthuboidxlst))
        (setq bestrec (nth 2 bestrec))
      )
      (list leastsigmajisu besthuboidxlst)
    )
  )
);함수12 defun 종료
;-----------------------------------------------------
;   함수13. hy_MergeOppPathLst 자기측 경로목록에 상대측 경로 병합
(defun hy_MergeOppPathLst (orgpathlstGap orgpathlstEul vtxlstGap vtxlstEul closedpGap closedpEul
                           bktpatharrarr pathdatarr oppp /
                           remownpathlst remopppathlst ownvtxlst ownclosedp ownidxpos oppidxpos ownwgtpos
                           oppwgtpos ownpntpos opppntpos pathidxinja ticka tickb grplst oppremrempathlst
                           pendopppath pendowntick nowownpath nowopptick nowgrp pendopptick pendpntGap
                           pendpntEul gyop pathidxlst pathidxarr pathidx chkpntGap chkpntEul uniqhubop
                           grphubopairlst remownvtxlst ownvtxidx cheotvtx prvvtx owntick grphubolst
                           ownpnt angstt angend i vtxA vtxB pntprv pntnxt angpathreclst ang opptick
                           header footer grp ownpathlst cheotowntick newgrphubopairlst grphuboreclst
                           cheotpath kkeutpath prvopppnt hapdist opppnt vec12 prvgrppair distlst
                           huboreclstlst huboreclst bestrec leastsigmadist remhuboidxlst newgrplst
                           huborec)
  (if oppp
    (progn
      (setq remownpathlst orgpathlstEul)
      (setq remopppathlst orgpathlstGap)
      (setq ownvtxlst vtxlstEul)
      (setq ownclosedp closedpEul)
      (setq ownidxpos 1)
      (setq oppidxpos 0)
      (setq ownwgtpos 3)
      (setq oppwgtpos 2)
      (setq ownpntpos 5)
      (setq opppntpos 4)
      (setq pathidxinja -1)
    )
    (progn
      (setq remownpathlst orgpathlstGap)
      (setq remopppathlst orgpathlstEul)
      (setq ownvtxlst vtxlstGap)
      (setq ownclosedp closedpGap)
      (setq ownidxpos 0)
      (setq oppidxpos 1)
      (setq ownwgtpos 2)
      (setq oppwgtpos 3)
      (setq ownpntpos 4)
      (setq opppntpos 5)
      (setq pathidxinja 1)
    )
  )
  ; 상대측 원본 경로를 자기측 tick, 상대측 tick 순으로 정렬
  (setq remopppathlst (vl-sort remopppathlst '(lambda (a b) (setq ticka (+ (nth ownidxpos a) (nth ownwgtpos a)))
                                                            (setq tickb (+ (nth ownidxpos b) (nth ownwgtpos b)))
                                                            (if (= ticka tickb)
                                                              (< (+ (nth oppidxpos a) (nth oppwgtpos a))
                                                                 (+ (nth oppidxpos b) (nth oppwgtpos b))
                                                              )
                                                              (< ticka tickb)
                                                            )
                                              )
                      )
  )
  ; 1차병합: 원본 자기측 경로와 교차 검사 및 자기측 tick별 그룹 구성
  (setq grplst nil)
  (setq oppremrempathlst nil)
  (while remopppathlst
    (setq pendopppath (car remopppathlst))
    (setq pendowntick (+ (nth ownidxpos pendopppath) (nth ownwgtpos pendopppath)))
    ; 현재 자기측 tick보다 앞선 원본 자기측 경로를 그룹으로 수록
    (while (and remownpathlst
                (< (nth ownidxpos (car remownpathlst)) pendowntick)
           )
      (setq nowownpath (car remownpathlst))
      (setq grplst (cons (list (nth ownidxpos nowownpath) nowownpath) grplst))
      (setq remownpathlst (cdr remownpathlst))
    )
    ; 동일 자기측 tick의 원본 자기측 경로 확보
    (setq nowownpath nil)
    (setq nowopptick nil)
    (setq nowgrp nil)
    (if (and remownpathlst
             (= (nth ownidxpos (car remownpathlst)) pendowntick)
        )
      (progn
        (setq nowownpath (car remownpathlst))
        (setq nowopptick (+ (nth oppidxpos nowownpath) (nth oppwgtpos nowownpath)))
        (setq nowgrp (list nowownpath))
        (setq remownpathlst (cdr remownpathlst))
      )
    )
    ; 동일 자기측 tick의 상대측 경로 검사 및 그룹 편입
    (while (and remopppathlst
                (= (+ (nth ownidxpos (car remopppathlst)) (nth ownwgtpos (car remopppathlst))) pendowntick)
           )
      (setq pendopppath (car remopppathlst))
      (setq pendopptick (+ (nth oppidxpos pendopppath) (nth oppwgtpos pendopppath)))
      (if (not (and nowownpath (= nowopptick pendopptick)))
        (progn
          (setq pendpntGap (nth 4 pendopppath))
          (setq pendpntEul (nth 5 pendopppath))
          (setq gyop nil)
          ; 공통 버킷의 원본 자기측 경로 식별자 수집 및 중복 제거
          (setq pathidxlst nil)
          (foreach bktidx (nth 7 pendopppath)
            (setq pathidxarr (vlax-variant-value (vlax-safearray-get-element bktpatharrarr bktidx)))
            (foreach pathidx (vlax-safearray->list pathidxarr)
              (if (> (* pathidxinja pathidx) 0)
                (setq pathidxlst (cons pathidx pathidxlst))
              )
            )
          )
          (setq pathidxlst (vl-sort pathidxlst '<))
          ; 원본 자기측 경로와 교차·중첩 검사
          (while (and pathidxlst (not gyop))
            (setq pathidx (car pathidxlst))
            (setq chkpntGap (list (vlax-safearray-get-element pathdatarr pathidx 0)
                                  (vlax-safearray-get-element pathdatarr pathidx 1)
                            )
            )
            (setq chkpntEul (list (vlax-safearray-get-element pathdatarr pathidx 2)
                                  (vlax-safearray-get-element pathdatarr pathidx 3)
                            )
            )
            (setq gyop (L2LInterCheck pendpntGap pendpntEul chkpntGap chkpntEul))
            (setq pathidxlst (cdr pathidxlst))
          )
          (if gyop
            (setq oppremrempathlst (cons pendopppath oppremrempathlst))
            (setq nowgrp (cons pendopppath nowgrp))
          )
        )
      )
      (setq remopppathlst (cdr remopppathlst))
    )
    (if nowgrp
      (setq grplst (cons (cons pendowntick (reverse nowgrp)) grplst))
    )
  )
  ; 나머지 원본 자기측 경로를 그룹으로 수록
  (foreach yoso remownpathlst
    (setq grplst (cons (list (nth ownidxpos yoso) yoso) grplst))
  )
  (setq remownpathlst nil)
  (setq grplst (reverse grplst))
  (setq oppremrempathlst (reverse oppremrempathlst))

  ; 2차병합: 그룹별 연결 후보 생성
  (setq uniqhubop T)
  (setq grphubopairlst nil)
  (setq remownvtxlst ownvtxlst)
  (setq ownvtxidx 0)
  (setq cheotvtx (car ownvtxlst))
  (setq prvvtx nil)
  (if ownclosedp
    (setq prvvtx (last ownvtxlst))
  )
  (foreach grppair grplst
    (setq owntick (car grppair))
    (setq nowgrp (cdr grppair))
    (setq grphubolst nil)
    (if (not (cdr nowgrp))
      (setq grphubolst (list nowgrp))
      (progn
        (setq ownpnt (nth ownpntpos (car nowgrp)))
        (setq angstt nil)
        (setq angend nil)
        ; 길이 0인 경로가 있으면 상대측 tick 순서로 후보 구성
        (if (not (vl-some '(lambda (x) (zerop (nth 6 x))) nowgrp))
          (progn
            (setq i (fix owntick))
            (while (< ownvtxidx i)
              (setq prvvtx (car remownvtxlst))
              (setq remownvtxlst (cdr remownvtxlst))
              (setq ownvtxidx (1+ ownvtxidx))
            )
            (setq vtxA prvvtx)
            (setq vtxB (cadr remownvtxlst))
            (if (/= owntick i)
              (setq vtxA (car remownvtxlst))
            )
            (if (and ownclosedp (not vtxB))
              (setq vtxB cheotvtx)
            )
            (setq pntprv nil)
            (setq pntnxt nil)
            (if vtxA
              (setq pntprv (list (car vtxA) (cadr vtxA)))
            )
            (if vtxB
              (setq pntnxt (list (car vtxB) (cadr vtxB)))
            )
            (cond
              (pntprv (setq angstt (angle ownpnt pntprv)))
              (pntnxt (setq angstt (angle ownpnt pntnxt)))
              (T (setq angstt 0.0))
            )
            (if (and pntprv pntnxt)
              (setq angend (rem (+ (- (angle ownpnt pntnxt) angstt) (* 2.0 pi)) (* 2.0 pi)))
            )
          )
        )
        ; 각 경로의 각도·상대측 tick·원래 순번을 정렬키로 확보
        (setq angpathreclst nil)
        (setq i 0)
        (foreach path nowgrp
          (setq ang 0.0)
          (if angstt
            (setq ang (rem (+ (- (angle ownpnt (nth opppntpos path)) angstt) (* 2.0 pi)) (* 2.0 pi)))
          )
          (setq opptick (+ (nth oppidxpos path) (nth oppwgtpos path)))
          (setq angpathreclst (cons (list ang opptick i path) angpathreclst))
          (setq i (1+ i))
        )
        (setq angpathreclst (vl-sort angpathreclst '(lambda (a b) (cond
                                                                    ((/= (car a) (car b)) (< (car a) (car b)))
                                                                    ((/= (cadr a) (cadr b)) (< (cadr a) (cadr b)))
                                                                    (T (< (nth 2 a) (nth 2 b)))
                                                                  )
                                                    )
                            )
        )
        (if (and angend (> angend 0.0))
          (progn
            ; 이전 자기측 방향에서 다음 자기측 방향으로 양쪽 영역을 각각 순회
            (setq header nil)
            (setq footer nil)
            (foreach yoso angpathreclst
              (if (< (car yoso) angend)
                (setq header (cons (nth 3 yoso) header))
                (setq footer (cons (nth 3 yoso) footer))
              )
            )
            (setq header (reverse header))
            (if (and header footer)
              (setq grphubolst (list (append header footer) (append footer header)))
              (setq grphubolst (list (append header footer)))
            )
          )
          (progn
            ; 개방 단부와 길이 0 경로 포함 그룹은 정순·역순 후보 구성
            (setq grp (mapcar '(lambda (x) (nth 3 x)) angpathreclst))
            (setq grphubolst (list grp (reverse grp)))
          )
        )
      )
    )
    (if (cdr grphubolst)
      (setq uniqhubop nil)
    )
    (setq grphubopairlst (cons (cons owntick grphubolst) grphubopairlst))
  )
  (setq grphubopairlst (reverse grphubopairlst))
  (setq ownpathlst nil)
  (if uniqhubop
    (foreach grppair grphubopairlst
      (foreach path (cadr grppair)
        (setq ownpathlst (cons path ownpathlst))
      )
    )
    (progn
      (setq cheotowntick (caar grplst))
      ; 자기측 폐합은 단일 후보 그룹이 있으면 그 그룹부터 계산
      (if ownclosedp
        (progn
          (setq header nil)
          (setq footer grphubopairlst)
          (while (and footer (> (length (cdr (car footer))) 1))
            (setq header (cons (car footer) header))
            (setq footer (cdr footer))
          )
          (if footer
            (setq grphubopairlst (append footer (reverse header)))
          )
        )
      )
      ; 복수 후보가 있을 때만 후보별 내부거리 계산
      (setq newgrphubopairlst nil)
      (foreach grppair grphubopairlst
        (setq grphuboreclst nil)
        (foreach grp (cdr grppair)
          (setq cheotpath (car grp))
          (setq kkeutpath (last grp))
          (setq prvopppnt (nth opppntpos cheotpath))
          (setq hapdist 0.0)
          (foreach path (cdr grp)
            (setq opppnt (nth opppntpos path))
            (setq vec12 (hy_ChaVec2d opppnt prvopppnt))
            (setq hapdist (+ hapdist (sqrt (hy_Dot2d vec12 vec12))))
            (setq prvopppnt opppnt)
          )
          (setq grphuboreclst (cons (list grp (nth opppntpos cheotpath) (nth opppntpos kkeutpath) hapdist) grphuboreclst))
        )
        (setq newgrphubopairlst (cons (cons (car grppair) (reverse grphuboreclst)) newgrphubopairlst))
      )
      (setq grphubopairlst (reverse newgrphubopairlst))
      ; 후보자료에 이전 그룹의 후보별 연결비용 목록 추가
      ; (경로목록 첫상대점 끝상대점 내부거리합 이전후보별연결거리목록)
      (setq prvgrppair nil)
      (if ownclosedp
        (setq prvgrppair (last grphubopairlst))
      )
      (setq newgrphubopairlst nil)
      (foreach grppair grphubopairlst
        (setq grphuboreclst nil)
        (foreach huborec (cdr grppair)
          (setq distlst nil)
          (foreach prvhuborec (cdr prvgrppair)
            (setq vec12 (hy_ChaVec2d (cadr huborec) (nth 2 prvhuborec)))
            (setq distlst (cons (sqrt (hy_Dot2d vec12 vec12)) distlst))
          )
          (setq grphuboreclst (cons (append huborec (list (reverse distlst))) grphuboreclst))
        )
        (setq newgrphubopairlst (cons (cons (car grppair) (reverse grphuboreclst)) newgrphubopairlst))
        (setq prvgrppair grppair)
      )
      (setq grphubopairlst (reverse newgrphubopairlst))
      ; 좌표자료와 분리한 평가자료를 누적비용 비교함수에 전달
      (setq huboreclstlst nil)
      (foreach grppair grphubopairlst
        (setq huboreclst nil)
        (foreach huborec (cdr grppair)
          (setq huboreclst (cons (list (nth 3 huborec) (nth 4 huborec)) huboreclst))
        )
        (setq huboreclstlst (cons (reverse huboreclst) huboreclstlst))
      )
      (setq bestrec (hy_GetBestConnect (reverse huboreclstlst) ownclosedp))
      (setq leastsigmadist (car bestrec))
      (setq remhuboidxlst (cadr bestrec))
      ; 함수가 반환한 후보번호로 그룹 구성
      (setq newgrplst nil)
      (foreach grppair grphubopairlst
        (setq huborec (nth (car remhuboidxlst) (cdr grppair)))
        (setq newgrplst (cons (cons (car grppair) (car huborec)) newgrplst))
        (setq remhuboidxlst (cdr remhuboidxlst))
      )
      (setq newgrplst (reverse newgrplst))
      ; 계산 시작점을 옮겼으면 원래 자기측 tick 시작점으로 복원
      (setq header nil)
      (setq footer newgrplst)
      (while (/= (caar footer) cheotowntick)
        (setq header (cons (car footer) header))
        (setq footer (cdr footer))
      )
      (setq grplst (append footer (reverse header)))
      (foreach grppair grplst
        (foreach path (cdr grppair)
          (setq ownpathlst (cons path ownpathlst))
        )
      )
    )
  )
  (setq ownpathlst (reverse ownpathlst))
  (list ownpathlst oppremrempathlst)
);함수13 defun 종료

;-----------------------------------------------------
; 메인명령어설정
;-----------------------------------------------------
(defun c:CNT (/ *error* osm blm dym cmd tol undop CNTss entGap entdatGap entEul entdatEul noudnum 
              vtxlstGap vtxlstEul closedpGap closedpEul dat70 polybit pntGap minhypsq minidxEul i j 
              remvtxlstEul vtx nxtvtx vec hypsq wgt pntEul header footer xvlst yvlst xvmin xvmax 
              yvmin yvmax gijunxv gijunyv edgelstGap edgelstEul vtxlenGap vtxlenEul xvgiri yvgiri 
              matgiri sejb totstep bktgiri hfbktgiri bktbitarr mat bktcenyv haeng haengvtxlstGap 
              haengvtxlstEul haengedgelstGap haengedgelstEul yv1 yv2 bktcenxv bktvtxlstGap bktvtxlstEul 
              bktedgelstGap bktedgelstEul xv1 xv2 vecinja bktpnt1 bktpnt2 det1 det2 bktbit bkt 
              bktpatharrarr bktpathpairlst pathlstGap path pathidx pathlstEul bktidx pathidxlst 
              pathidxarr pathdatarr orgpathlstGap orgpathlstEul pathlstrec remrempathlstEul 
              remrempathlstGap elevGap elevEul invnoudnum noudelev noudclosedp noudcons noudpathlst
              noudvtxlst nowelev noudwgtGap noudwgtEul revpGap revpEul noudrevp)
  (vl-load-com)
  (princ "\n등고선 보간 명령접수!")
  (setq osm (getvar "OSMODE"))
  (setq blm (getvar "BLIPMODE"))
  (setq dym (getvar "DYNMODE"))
  (setq cmd (getvar "CMDECHO"))
  (setq tol 0.000001)
  (setq undop nil)
  (setq CNTss (ssadd))
  
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar "OSMODE" osm)
    (setvar "BLIPMODE" blm)
    (setvar "DYNMODE" dym)
    (if entGap (redraw entGap 4))
    (if entEul (redraw entEul 4))
    (setq CNTss (cadr (sssetfirst nil CNTss)))
    (if undop (command-s "UNDO" "E"))
    (setvar "CMDECHO" cmd)
    (princ)
  ) 

  ; 과정01. 사용자로부터 등고선 확보
  (setvar "CMDECHO" 0)
  (command "UNDO" "BE")
  (setq undop T)
  (setvar "OSMODE" 0)
  (setvar "BLIPMODE" 0)
  (setvar "DYNMODE" 3)
  
  (setq entGap (car (entsel "\n첫번째 등고선 선택: ")))
  (if (not entGap)
    (progn
      (princ "등고선 선택 실패!")
      (exit)
    )
    (if (/= "LWPOLYLINE" (cdr (assoc 0 (setq entdatGap (entget entGap)))))
      (progn
        (setq entGap nil)
        (princ "폴리선으로 선택하세요!")
        (exit)
      )
    )
  )
  (redraw entGap 3)
  (setq entEul (car (entsel "\n두번째 등고선 선택: ")))
  (if (not entEul)
    (progn
      (princ "등고선 선택 실패!")
      (exit)
    )
    (if (/= "LWPOLYLINE" (cdr (assoc 0 (setq entdatEul (entget entEul)))))
      (progn
        (setq entEul nil)
        (princ "폴리선으로 선택하세요!")
        (exit)
      )
    )
  )
  (redraw entEul 3)
  (princ "\n과정01. 사용자로부터 등고선 확보 완료") 
  
  ; 과정02. 사용자로부터 구간분할수 확보  
  (if (not oldCNT)
    (setq oldCNT 5)
  )
  (setq noudnum (getint (strcat "\n구간 분할 수<"(itoa oldCNT)">: ")))
  (if (not noudnum) 
    (setq noudnum oldCNT)
  )
  (if (< noudnum 2)
    (progn
      (alert "2개의 구간 이상으로 분할되어야 합니다.")
      (exit)
    )
  )
  (setq oldCNT noudnum)
  (princ "\n과정02. 사용자로부터 구간분할수 확보 완료") 
  ; 입력 대기시간을 제외한 처리시간 측정 시작
  ;(setq sttmsec (float (getvar "MILLISECS")))

    ; 과정03. 두 등고선의 2D정점리스트 확보
  (setq vtxlstGap (GetPolyVtx entdatGap))
  (setq vtxlstEul (GetPolyVtx entdatEul))
  ;(princ (strcat "\n[CNT 정본] 입력 정점수: 갑 "
  ;               (itoa (length vtxlstGap))
  ;               "개, 을 "
  ;               (itoa (length vtxlstEul))
  ;               "개, 합계 "
  ;               (itoa (+ (length vtxlstGap) (length vtxlstEul)))
  ;               "개"
  ;       )
  ;)
  (setq closedpGap nil)
  (setq closedpEul nil)
  (setq dat70 (cdr (assoc 70 entdatGap)))
  (setq polybit (logand dat70 128))
  (if (zerop (rem dat70 2))
    (if (BeSuitPnt (car vtxlstGap) (last vtxlstGap) tol)
      (progn
        (setq closedpGap T)
        (setq vtxlstGap (reverse (cdr (reverse vtxlstGap))))
      )
    )
    (if (BeSuitPnt (car vtxlstGap) (last vtxlstGap) tol)
      (progn
        (setq closedpGap T)
        (setq vtxlstGap (reverse (cdr (reverse vtxlstGap))))
      )
      (setq closedpGap T)
    )
  )
  (setq revpGap nil)
  (if (and closedpGap (hy_CounterClockwisep vtxlstGap))
    (progn
      (setq vtxlstGap (reverse vtxlstGap))
      (setq revpGap T)
    )
  )
  (setq dat70 (cdr (assoc 70 entdatEul)))
  (if (zerop (rem dat70 2))
    (if (BeSuitPnt (car vtxlstEul) (last vtxlstEul) tol)
      (progn
        (setq closedpEul T)
        (setq vtxlstEul (reverse (cdr (reverse vtxlstEul))))
      )
    )
    (if (BeSuitPnt (car vtxlstEul) (last vtxlstEul) tol)
      (progn
        (setq closedpEul T)
        (setq vtxlstEul (reverse (cdr (reverse vtxlstEul))))
      )
      (setq closedpEul T)
    )
  )
  (setq revpEul nil)
  (if (and closedpEul (hy_CounterClockwisep vtxlstEul))
    (progn
      (setq vtxlstEul (reverse vtxlstEul))
      (setq revpEul T)
    )
  )
  ; 폐합·폐합은 갑 시작점의 최근접 을 위치를 기준으로 을 정점열 회전
  (if (and closedpGap closedpEul)
    (progn
      (setq pntGap (car vtxlstGap))
      (setq minhypsq nil)
      (setq minidxEul 0)
      (setq i 0)
      (setq remvtxlstEul vtxlstEul)
      (while remvtxlstEul
        (setq vtx (car remvtxlstEul))
        (setq nxtvtx (cadr remvtxlstEul))
        (if (not nxtvtx)
          (setq nxtvtx (car vtxlstEul))
        )
        (setq vec (list (- (car nxtvtx) (car vtx)) (- (cadr nxtvtx) (cadr vtx))))
        (setq hypsq (+ (* (car vec) (car vec)) (* (cadr vec) (cadr vec))))
        (setq wgt 0.0)
        (if (> hypsq 0.0)
          (setq wgt (max 0.0 (min 1.0 (/ (+ (* (- (car pntGap) (car vtx)) (car vec))
                                            (* (- (cadr pntGap) (cadr vtx)) (cadr vec))
                                         )
                                         hypsq
                                      )
                             )
                    )
          )
        )
        (setq pntEul (list (+ (car vtx) (* wgt (car vec))) (+ (cadr vtx) (* wgt (cadr vec)))))
        (setq hypsq (+ (expt (- (car pntGap) (car pntEul)) 2) (expt (- (cadr pntGap) (cadr pntEul)) 2)))
        (if (or (not minhypsq) (< hypsq minhypsq))
          (progn
            (setq minhypsq hypsq)
            (setq minidxEul i)
            (if (= wgt 1.0)
              (setq minidxEul (rem (1+ i) (length vtxlstEul)))
            )
          )
        )
        (setq remvtxlstEul (cdr remvtxlstEul))
        (setq i (1+ i))
      )
      (setq header nil)
      (setq footer vtxlstEul)
      (setq i 0)
      (while (< i minidxEul)
        (setq header (cons (car footer) header))
        (setq footer (cdr footer))
        (setq i (1+ i))
      )
      (setq vtxlstEul (append footer (reverse header)))
    )
  )
  (if closedpGap
    (setq vtxlstGap (append vtxlstGap (list (car vtxlstGap))))
  )
  (if closedpEul
    (setq vtxlstEul (append vtxlstEul (list (car vtxlstEul))))
  )
  (princ "\n과정03. 두 등고선의 2D정점리스트 확보 완료") 

  ; 과정04. 연산용 자료구조 구축
  (setq xvlst (append (mapcar 'car vtxlstGap) (mapcar 'car vtxlstEul)))
  (setq yvlst (append (mapcar 'cadr vtxlstGap) (mapcar 'cadr vtxlstEul)))
  (setq xvmin (apply 'min xvlst))
  (setq xvmax (apply 'max xvlst))
  (setq yvmin (apply 'min yvlst))
  (setq yvmax (apply 'max yvlst))
  (setq gijunxv (* 0.5 (+ xvmin xvmax)))
  (setq gijunyv (* 0.5 (+ yvmin yvmax)))
  (setq i -1)
  (setq vtxlstGap (mapcar '(lambda (x) (setq i (1+ i))
                                       (list (- (car x) gijunxv) (- (cadr x) gijunyv) i)
                           ) 
                           vtxlstGap
                  )
  )
  (setq edgelstGap (mapcar '(lambda (a b) (list (list (car a) (cadr a)) 
                                                (list (- (car b) (car a)) (- (cadr b) (cadr a)))
                                                (caddr a)
                                                (+ (expt (- (car b) (car a)) 2) (expt (- (cadr b) (cadr a)) 2))
                                          )
                            )
                            vtxlstGap
                            (cdr vtxlstGap)
                   )
  )
  (if closedpGap
    (setq vtxlstGap (reverse (cdr (reverse vtxlstGap))))
  )
  (setq i -1)
  (setq vtxlstEul (mapcar '(lambda (x) (setq i (1+ i))
                                       (list (- (car x) gijunxv) (- (cadr x) gijunyv) i)
                           ) 
                           vtxlstEul
                  )
  )
  (setq edgelstEul (mapcar '(lambda (a b) (list (list (car a) (cadr a)) 
                                                (list (- (car b) (car a)) (- (cadr b) (cadr a)))
                                                (caddr a)
                                                (+ (expt (- (car b) (car a)) 2) (expt (- (cadr b) (cadr a)) 2))
                                          )
                            )
                            vtxlstEul
                            (cdr vtxlstEul)
                   )
  )
  (if closedpEul
    (setq vtxlstEul (reverse (cdr (reverse vtxlstEul))))
  )
  (setq vtxlenGap (length vtxlstGap))
  (setq vtxlenEul (length vtxlstEul))
  (setq xvgiri (- xvmax xvmin))
  (setq yvgiri (- yvmax yvmin))
  (setq matgiri (max xvgiri yvgiri))
  (setq sejb (min (exp 1.5) (/ matgiri (float (min xvgiri yvgiri)))))
  (setq totstep (max 2 (fix (* (/ (expt (* vtxlenGap vtxlenEul) 0.25) (exp 1)) sejb))))
  (setq matgiri (* 1.01 matgiri))
  (setq bktgiri (/ matgiri (float totstep)))
  (setq hfbktgiri (* 0.5 bktgiri))
  (setq bktbitarr (vlax-make-safearray vlax-vbInteger (cons 0 (1- (* totstep totstep)))))
  (setq mat nil)
  (setq i 0)
  (while (< i totstep)
    (setq bktcenyv (* (+ i (* 0.5 (- 1 totstep))) bktgiri))
    (setq haeng nil)
    (setq yvmin (- bktcenyv hfbktgiri))
    (setq yvmax (+ bktcenyv hfbktgiri))
    (setq haengvtxlstGap nil)
    (setq haengvtxlstEul nil)
    (setq haengedgelstGap nil)
    (setq haengedgelstEul nil)
    (foreach yoso vtxlstGap
      (if (and (<= yvmin (cadr yoso)) (< (cadr yoso) yvmax))
        (setq haengvtxlstGap (cons yoso haengvtxlstGap))
      )
    )
    (foreach yoso vtxlstEul
      (if (and (<= yvmin (cadr yoso)) (< (cadr yoso) yvmax))
        (setq haengvtxlstEul (cons yoso haengvtxlstEul))
      )
    )
    (foreach yoso edgelstGap
      (setq yv1 (cadar yoso))
      (setq yv2 (+ yv1 (cadadr yoso)))
      (if (and (<= yvmin (max yv1 yv2))
               (< (min yv1 yv2) yvmax)
               (> (last yoso) 0)
          )
        (setq haengedgelstGap (cons yoso haengedgelstGap))
      )
    )
    (foreach yoso edgelstEul
      (setq yv1 (cadar yoso))
      (setq yv2 (+ yv1 (cadadr yoso)))
      (if (and (<= yvmin (max yv1 yv2))
               (< (min yv1 yv2) yvmax)
               (> (last yoso) 0)
          )
        (setq haengedgelstEul (cons yoso haengedgelstEul))
      )
    )
    (setq j 0)
    (while (< j totstep)
      (setq bktcenxv (* (+ j (* 0.5 (- 1 totstep))) bktgiri))
      (setq xvmin (- bktcenxv hfbktgiri))
      (setq xvmax (+ bktcenxv hfbktgiri))
      (setq bktvtxlstGap nil)
      (setq bktvtxlstEul nil)
      (setq bktedgelstGap nil)
      (setq bktedgelstEul nil)
      (foreach yoso haengvtxlstGap
        (if (and (<= xvmin (car yoso)) (< (car yoso) xvmax))
          (setq bktvtxlstGap (cons yoso bktvtxlstGap))
        )
      )
      (foreach yoso haengvtxlstEul
        (if (and (<= xvmin (car yoso)) (< (car yoso) xvmax))
          (setq bktvtxlstEul (cons yoso bktvtxlstEul))
        )
      )
      (foreach yoso haengedgelstGap
        (setq xv1 (caar yoso))
        (setq vec (cadr yoso))
        (setq xv2 (+ xv1 (car vec)))
        (if (and (<= xvmin (max xv1 xv2))
                 (< (min xv1 xv2) xvmax)
            )
          (progn
            (setq vtx (car yoso))
            (setq vecinja (* (car vec) (cadr vec)))
            (cond
              ((zerop vecinja) (setq bktedgelstGap (cons yoso bktedgelstGap)))
              ((minusp vecinja) 
               (progn
                 (setq bktpnt1 (list xvmin yvmin))
                 (setq bktpnt2 (list xvmax yvmax))
                 (setq det1 (hy_det2d vec (hy_ChaVec2d bktpnt1 vtx)))
                 (setq det2 (hy_det2d vec (hy_ChaVec2d bktpnt2 vtx)))
                 (if (or (minusp (* det1 det2)) (zerop det1))
                   (setq bktedgelstGap (cons yoso bktedgelstGap))
                 )
              ))
              (T 
               (progn
                 (setq bktpnt1 (list xvmin yvmax))
                 (setq bktpnt2 (list xvmax yvmin))
                 (setq det1 (hy_det2d vec (hy_ChaVec2d bktpnt1 vtx)))
                 (setq det2 (hy_det2d vec (hy_ChaVec2d bktpnt2 vtx)))
                 (if (minusp (* det1 det2))
                   (setq bktedgelstGap (cons yoso bktedgelstGap))
                 )
              ))
            )
          )
        )
      )
      (foreach yoso haengedgelstEul
        (setq xv1 (caar yoso))
        (setq vec (cadr yoso))
        (setq xv2 (+ xv1 (car vec)))
        (if (and (<= xvmin (max xv1 xv2))
                 (< (min xv1 xv2) xvmax)
            )
          (progn
            (setq vtx (car yoso))
            (setq vecinja (* (car vec) (cadr vec)))
            (cond
              ((zerop vecinja) (setq bktedgelstEul (cons yoso bktedgelstEul)))
              ((minusp vecinja) 
               (progn
                 (setq bktpnt1 (list xvmin yvmin))
                 (setq bktpnt2 (list xvmax yvmax))
                 (setq det1 (hy_det2d vec (hy_ChaVec2d bktpnt1 vtx)))
                 (setq det2 (hy_det2d vec (hy_ChaVec2d bktpnt2 vtx)))
                 (if (or (minusp (* det1 det2)) (zerop det1))
                   (setq bktedgelstEul (cons yoso bktedgelstEul))
                 )
              ))
              (T 
               (progn
                 (setq bktpnt1 (list xvmin yvmax))
                 (setq bktpnt2 (list xvmax yvmin))
                 (setq det1 (hy_det2d vec (hy_ChaVec2d bktpnt1 vtx)))
                 (setq det2 (hy_det2d vec (hy_ChaVec2d bktpnt2 vtx)))
                 (if (minusp (* det1 det2))
                   (setq bktedgelstEul (cons yoso bktedgelstEul))
                 )
              ))
            )
          )
        )
      )
      (setq bktbit 0)
      (if (or bktvtxlstGap bktedgelstGap)
        (setq bktbit 1)
      )
      (if (or bktvtxlstEul bktedgelstEul)
        (setq bktbit (+ bktbit 2))
      )
      (vlax-safearray-put-element bktbitarr (+ (* i totstep) j) bktbit)
      (setq bkt (list (list bktcenxv bktcenyv) bktvtxlstGap bktvtxlstEul
                      bktedgelstGap bktedgelstEul
                )
      )
      (setq haeng (cons bkt haeng))
      (setq j (1+ j))
    )
    (setq mat (cons (reverse haeng) mat))
    (setq i (1+ i))
  )
  (setq mat (reverse mat))
  (princ (strcat "\n공간분할: " (itoa totstep) " x " (itoa totstep)))
  (princ "\n과정04. 두 등고선의 연산용 자료구조 구축완료")
  
  ; 과정05. 각 정점에서 상대등고선에 닿는 최단경로 리스트화
  (setq bktpatharrarr (vlax-make-safearray vlax-vbVariant (cons 0 (1- (* totstep totstep)))))
  (setq bktpathpairlst nil)
  (setq pathlstGap nil)
  (foreach yoso vtxlstGap
    (setq path (hy_GetShortPath2VtxLst yoso mat bktbitarr totstep matgiri hfbktgiri tol nil))
    (if path
      (progn
        (setq pathlstGap (cons path pathlstGap))
        (setq pathidx (1+ (car path)))
        (foreach bktidx (nth 7 path)
          (setq bktpathpairlst (cons (list bktidx pathidx) bktpathpairlst))
        )
      )
    )
  )
  (setq pathlstGap (reverse pathlstGap))
  (setq pathlstEul nil)
  (foreach yoso vtxlstEul
    (setq path (hy_GetShortPath2VtxLst yoso mat bktbitarr totstep matgiri hfbktgiri tol T))
    (if path
      (progn
        (setq pathlstEul (cons path pathlstEul))
        (setq pathidx (- (1+ (cadr path))))
        (foreach bktidx (nth 7 path)
          (setq bktpathpairlst (cons (list bktidx pathidx) bktpathpairlst))
        )
      )
    )
  )
  (setq pathlstEul (reverse pathlstEul))
  (setq bktpathpairlst (vl-sort bktpathpairlst '(lambda (a b) (if (= (car a) (car b))
                                                                (< (cadr a) (cadr b))
                                                                (< (car a) (car b))
                                                              )
                                                )
                       )
  )
  (while bktpathpairlst
    (setq bktidx (caar bktpathpairlst))
    (setq pathidxlst nil)
    (while (and bktpathpairlst (= bktidx (caar bktpathpairlst)))
      (setq pathidxlst (cons (cadar bktpathpairlst) pathidxlst))
      (setq bktpathpairlst (cdr bktpathpairlst))
    )
    (setq pathidxarr (vlax-make-safearray vlax-vbLong (cons 0 (1- (length pathidxlst)))))
    (vlax-safearray-fill pathidxarr pathidxlst)
    (vlax-safearray-put-element bktpatharrarr 
                                bktidx 
                                (vlax-make-variant pathidxarr (+ vlax-vbArray vlax-vbLong))
    )
  )
  (setq pathdatarr (vlax-make-safearray vlax-vbDouble (cons (- vtxlenEul) vtxlenGap) '(0 . 5)))
  (foreach yoso pathlstGap
    (setq pathidx (1+ (car yoso)))
    (setq pntGap (nth 4 yoso))
    (setq pntEul (nth 5 yoso))
    (vlax-safearray-put-element pathdatarr pathidx 0 (car pntGap))
    (vlax-safearray-put-element pathdatarr pathidx 1 (cadr pntGap))
    (vlax-safearray-put-element pathdatarr pathidx 2 (car pntEul))
    (vlax-safearray-put-element pathdatarr pathidx 3 (cadr pntEul))
    (vlax-safearray-put-element pathdatarr pathidx 4 (+ (car yoso) (nth 2 yoso)))
    (vlax-safearray-put-element pathdatarr pathidx 5 (+ (cadr yoso) (nth 3 yoso)))
  )
  (foreach yoso pathlstEul
    (setq pathidx (- (1+ (cadr yoso))))
    (setq pntGap (nth 4 yoso))
    (setq pntEul (nth 5 yoso))
    (vlax-safearray-put-element pathdatarr pathidx 0 (car pntGap))
    (vlax-safearray-put-element pathdatarr pathidx 1 (cadr pntGap))
    (vlax-safearray-put-element pathdatarr pathidx 2 (car pntEul))
    (vlax-safearray-put-element pathdatarr pathidx 3 (cadr pntEul))
    (vlax-safearray-put-element pathdatarr pathidx 4 (+ (car yoso) (nth 2 yoso)))
    (vlax-safearray-put-element pathdatarr pathidx 5 (+ (cadr yoso) (nth 3 yoso)))
  )
  (princ (strcat "\n첫번째 등고선에서 그은 최단경로는 " (itoa (length pathlstGap)) "개, 두번째 등고선에서 그은 최단경로는 " (itoa (length pathlstEul)) "개."))
  (princ "\n과정05. 각 정점에서 상대등고선에 닿는 최단경로 리스트화 완료") 
  
  ; 과정06. 정렬된 최단경로리스트의 병합
  (setq orgpathlstGap pathlstGap)
  (setq orgpathlstEul pathlstEul)
  (setq pathlstrec (hy_MergeOppPathLst orgpathlstGap orgpathlstEul vtxlstGap vtxlstEul
                                       closedpGap closedpEul bktpatharrarr pathdatarr nil
                   )
  )
  (setq pathlstGap (car pathlstrec))
  (setq remrempathlstEul (cadr pathlstrec))
  (setq pathlstrec (hy_MergeOppPathLst orgpathlstGap orgpathlstEul vtxlstGap vtxlstEul
                                       closedpGap closedpEul bktpatharrarr pathdatarr T
                   )
  )
  (setq pathlstEul (car pathlstrec))
  (setq remrempathlstGap (cadr pathlstrec))
  (princ (strcat "\n이제, 첫번째 경로는 " (itoa (length pathlstGap)) "개, 두번째 경로는 " (itoa (length pathlstEul)) "개."))
  ;(princ (strcat "\n이제, 갑에 못들어간 을경로는 " (itoa (length remrempathlstEul)) "개, 을에 못들어간 갑경로는 " (itoa (length remrempathlstGap)) "개."))
  (princ "\n과정06. 최단경로리스트의 적정위치에 상대편 리스트요소 병합 완료")
  
  ; 과정07. 구간 분할 수에 따른 새 등고선 생성
  (setq elevGap (cdr (assoc 38 entdatGap)))
  (setq elevEul (cdr (assoc 38 entdatEul)))
  (setq invnoudnum (/ 1 (float noudnum)))
  (setq noudelev (* (- elevEul elevGap) invnoudnum))
  (setq i 0)
  (repeat (1- noudnum)
    (setq i (1+ i))
    (setq noudclosedp nil)
    (setq noudcons nil)
    (setq nowelev nil)
    (setq noudwgtGap (* (- noudnum i) invnoudnum))
    (setq noudwgtEul (* i invnoudnum))
    (cond
      ((< (* i 2) noudnum) 
       (progn
         (setq noudpathlst pathlstGap)
         (setq noudclosedp closedpGap)
         (setq noudrevp revpGap)
       ))
      ((= (* i 2) noudnum)
       (if (> (length pathlstGap) (length pathlstEul))
         (progn
           (setq noudpathlst pathlstGap)
           (setq noudclosedp closedpGap)
           (setq noudrevp revpGap)
         )
         (progn
           (setq noudpathlst pathlstEul)
           (setq noudclosedp closedpEul)
           (setq noudrevp revpEul)
         )
       ))
      ((> (* i 2) noudnum) 
       (progn
         (setq noudpathlst pathlstEul)
         (setq noudclosedp closedpEul)
         (setq noudrevp revpEul)
       ))
    )
    (setq noudvtxlst (mapcar '(lambda (x) (setq pntGap (hy_SclVec2d (nth 4 x) noudwgtGap)) 
                                          (setq pntEul (hy_SclVec2d (nth 5 x) noudwgtEul))
                                          (list (+ (car pntGap) (car pntEul) gijunxv)
                                                (+ (cadr pntGap) (cadr pntEul) gijunyv)
                                          )
                              ) 
                              noudpathlst
                     )
    )
    (if noudrevp
      (setq noudvtxlst (reverse noudvtxlst))
    )
    (setq nowelev (+ elevGap (* i noudelev)))
    (if noudclosedp
      (setq noudcons (vl-list* (cons 0 "LWPOLYLINE") 
                               (cons 100 "AcDbEntity")
                               (cons 100 "AcDbPolyline")
                               (cons 90 (length noudvtxlst))
                               (cons 38 nowelev)
                               (cons 70 (+ 1 polybit))
                               (mapcar '(lambda (x) (cons 10 x)) noudvtxlst)
                     )
      )
      (setq noudcons (vl-list* (cons 0 "LWPOLYLINE") 
                               (cons 100 "AcDbEntity")
                               (cons 100 "AcDbPolyline")
                               (cons 90 (length noudvtxlst))
                               (cons 38 nowelev)
                               (cons 70 polybit)
                               (mapcar '(lambda (x) (cons 10 x)) noudvtxlst)
                     )
      )
    )
    (entmake noudcons)
    (ssadd (entlast) CNTss)
    (princ (strcat "\n과정07. " (itoa i) "/" (itoa noudnum) "지점의 가짜등고선 생성완료"))
  )

  ; 과정08. 명령이행 고지 및 하이라이트 제거
  (redraw entGap 4)
  (redraw entEul 4)
  (setvar "OSMODE" osm)
  (setvar "BLIPMODE" blm)
  (setvar "DYNMODE" dym)
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (setq CNTss (cadr (sssetfirst nil CNTss)))
  (princ (strcat "\n따라단! 등고선 " (itoa noudnum) "분할 보간완료"))
  ;(setq elapsedmsec (- (float (getvar "MILLISECS")) sttmsec))
  ;(if (minusp elapsedmsec)
  ;  (setq elapsedmsec (+ elapsedmsec 4294967296.0))
  ;)
  ;(princ (strcat "\n[CNT 정본] 입력완료 후 처리시간: "
  ;               (rtos (/ elapsedmsec 1000.0) 2 3)
  ;               "초"
  ;       )
  ;)
  (princ)
); defun 종료

(princ)