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
;  갱신: 2026.12.14
;=====================================================
; 작동과정 (명령창 "CNT" 입력)
  ; 과정01. 사용자로부터 등고선 확보
  ; 과정02. 사용자로부터 구간분할수 확보
  ; 과정03. 두 등고선의 2D정점리스트 확보 및 정규화
  ; 과정04. 연산용 자료구조 구축
  ; 과정05. 양측 등고선의 보간경로 확보
  ; 과정06. 양측 보간경로의 상호병합 및 단부 보강
  ; 과정07. 보간영역 하자검출 (추후구현예정)
  ; 과정08. 보간영역 하자해소 (추후구현예정)
  ; 과정09. 구간 분할 수에 따른 새 등고선 생성
  ; 과정10. 명령이행 고지 및 하이라이트 제거

;-----------------------------------------------------
; 함수설정
;-----------------------------------------------------
;   함수01. SaigapCheck 범위 내부의 숫자인지 확인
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
;   함수09. BeSuitPnt 두 점의 공차 내 일치 여부 확인
(defun BeSuitPnt (pnt1 pnt2 tol)
  (< (+ (expt (- (car pnt2) (car pnt1)) 2) 
        (expt (- (cadr pnt2) (cadr pnt1)) 2)
     )
     (* tol tol)
  )
);함수09 defun 종료
;-----------------------------------------------------
;   함수10. hy_JinGyop 끝점 여유비를 적용한 두 선분의 내부 교차 여부 확인
(defun hy_JinGyop (pnt1 pnt2 pntA pntB alw / vec12 vecAB vec1A det)
  (setq vec12 (hy_ChaVec2d pnt2 pnt1))
  (setq vecAB (hy_ChaVec2d pntB pntA))
  (setq det (hy_Det2d vec12 vecAB))
  (if (/= det 0)
    (progn
      (setq vec1A (hy_ChaVec2d pntA pnt1))
      (setq alw (* det alw))
      (and (SaigapCheck (hy_Det2d vec1A vecAB) alw (- det alw))
           (SaigapCheck (hy_Det2d vec1A vec12) alw (- det alw))
      )
    )
  )
);함수10 defun 종료
;-----------------------------------------------------
;   함수11. hy_NormalizeBoard 볼록포에 따른 보간영역의 정점열 및 진행방향 정규화
(defun hy_NormalizeBoard (vtxlstGap vtxlstEul closedpGap closedpEul / i j
                          totvtxlst cvhlstD cvhlstU cvhlst vtx0 vtx1 vtx2 x0 y0 x1 y1 x2 y2
                          prvvtx nowvtx prvoppp nowoppp sttidxGap sttidxEul endidxGap endidxEul
                          ccwpGap ccwpEul nrmvtxlstGap nrmvtxlstEul nrmclosedpGap nrmclosedpEul
                          revpGap revpEul cvhdat sttidx endidx remvtxlst
                          oppp vtxlst vtxlen closedp oppvtx revp insidep xv yv det
                          remcvhlst idx0 idx1 tmp chkvtxlst)
  (setq i -1)
  (setq j -1)
  (setq totvtxlst (append (mapcar '(lambda (x) (setq i (1+ i)) (list (car x) (cadr x) i nil)) vtxlstGap)
                          (mapcar '(lambda (x) (setq j (1+ j)) (list (car x) (cadr x) j T)) vtxlstEul)
                  )
  )
  (setq totvtxlst (vl-sort totvtxlst '(lambda (a b) (if (= (car a) (car b))
                                                      (< (cadr a) (cadr b))
                                                      (< (car a) (car b))
                                                    )
                                      )
                  )
  )
  (setq cvhlstD nil)
  (setq cvhlstU nil)
  (foreach yoso totvtxlst
    (setq x2 (car yoso))
    (setq y2 (cadr yoso))
    (while (and (cdr cvhlstD)
                (progn
                  (setq vtx0 (cadr cvhlstD))
                  (setq vtx1 (car cvhlstD))
                  (setq x0 (car vtx0))
                  (setq y0 (cadr vtx0))
                  (setq x1 (car vtx1))
                  (setq y1 (cadr vtx1))
                  (< (- (* (- x1 x0) (- y2 y1))
                        (* (- y1 y0) (- x2 x1))
                     )
                     0
                  )
                )
           )
      (setq cvhlstD (cdr cvhlstD))
    )
    (setq cvhlstD (cons yoso cvhlstD))
    (while (and (cdr cvhlstU)
                (progn
                  (setq vtx0 (cadr cvhlstU))
                  (setq vtx1 (car cvhlstU))
                  (setq x0 (car vtx0))
                  (setq y0 (cadr vtx0))
                  (setq x1 (car vtx1))
                  (setq y1 (cadr vtx1))
                  (> (- (* (- x1 x0) (- y2 y1))
                        (* (- y1 y0) (- x2 x1))
                     )
                     0
                  )
                )
           )
      (setq cvhlstU (cdr cvhlstU))
    )
    (setq cvhlstU (cons yoso cvhlstU))
  )
  (setq cvhlst (append (cdr (reverse cvhlstD)) (cdr cvhlstU)))
  (setq prvvtx (car totvtxlst))
  (setq prvoppp (cadddr prvvtx))
  (foreach yoso cvhlst
    (setq nowoppp (cadddr yoso))
    (if (not (eq prvoppp nowoppp))
      (if nowoppp
        (progn
          (setq sttidxGap (caddr prvvtx))
          (setq sttidxEul (caddr yoso))
        )
        (progn
          (setq endidxGap (caddr yoso))
          (setq endidxEul (caddr prvvtx))
        )
      )
    )
    (setq prvvtx yoso)
    (setq prvoppp nowoppp)
  )
  (if closedpGap
    (progn
      (setq sttidx (vl-some '(lambda (x) (if (not (cadddr x)) (caddr x))) totvtxlst))
      (setq remvtxlst vtxlstGap)
      (if (= sttidx 0)
        (setq vtx0 (last remvtxlst))
        (progn
          (repeat (1- sttidx)
            (setq remvtxlst (cdr remvtxlst))
          )
          (setq vtx0 (car remvtxlst))
          (setq remvtxlst (cdr remvtxlst))
        )
      )
      (setq vtx1 (car remvtxlst))
      (setq vtx2 (cadr remvtxlst))
      (if (not vtx2) (setq vtx2 (car vtxlstGap)))
      (setq x0 (car vtx0))
      (setq y0 (cadr vtx0))
      (setq x1 (car vtx1))
      (setq y1 (cadr vtx1))
      (setq x2 (car vtx2))
      (setq y2 (cadr vtx2))
      (setq ccwpGap (> (- (* (- x1 x0) (- y2 y1))
                         (* (- y1 y0) (- x2 x1))
                      )
                      0
                   )
      )
    )
  )
  (if closedpEul
    (progn
      (setq sttidx (vl-some '(lambda (x) (if (cadddr x) (caddr x))) totvtxlst))
      (setq remvtxlst vtxlstEul)
      (if (= sttidx 0)
        (setq vtx0 (last remvtxlst))
        (progn
          (repeat (1- sttidx)
            (setq remvtxlst (cdr remvtxlst))
          )
          (setq vtx0 (car remvtxlst))
          (setq remvtxlst (cdr remvtxlst))
        )
      )
      (setq vtx1 (car remvtxlst))
      (setq vtx2 (cadr remvtxlst))
      (if (not vtx2) (setq vtx2 (car vtxlstEul)))
      (setq x0 (car vtx0))
      (setq y0 (cadr vtx0))
      (setq x1 (car vtx1))
      (setq y1 (cadr vtx1))
      (setq x2 (car vtx2))
      (setq y2 (cadr vtx2))
      (setq ccwpEul (> (- (* (- x1 x0) (- y2 y1))
                         (* (- y1 y0) (- x2 x1))
                      )
                      0
                   )
      )
    )
  )
  ; 원정점열의 방향 및 정규화 초기값
  (setq nrmvtxlstGap vtxlstGap)
  (setq nrmvtxlstEul vtxlstEul)
  (setq nrmclosedpGap closedpGap)
  (setq nrmclosedpEul closedpEul)
  (if closedpGap (setq revpGap (not ccwpGap)))
  (if closedpEul (setq revpEul ccwpEul))
  (if sttidxGap
    (progn
      ; 횡단경계 확보형
      (setq nrmclosedpGap nil)
      (setq nrmclosedpEul nil)
      (if (not closedpGap) (setq revpGap (> sttidxGap endidxGap)))
      (if (not closedpEul) (setq revpEul (> sttidxEul endidxEul)))
      ; 갑측 절단 및 절개
      (if (or closedpGap (/= sttidxGap endidxGap))
        (progn
          (setq sttidx sttidxGap)
          (setq endidx endidxGap)
          (if revpGap
            (progn
              (setq sttidx endidxGap)
              (setq endidx sttidxGap)
            )
          )
          (setq remvtxlst vtxlstGap)
          (repeat sttidx
            (setq remvtxlst (cdr remvtxlst))
          )
          (setq nrmvtxlstGap nil)
          (setq endidxGap (- endidx sttidx))
          (if (<= endidxGap 0)
            (progn
              (setq endidxGap (+ endidxGap (1+ i)))
              (foreach yoso remvtxlst
                (setq nrmvtxlstGap (cons yoso nrmvtxlstGap))
              )
              (setq remvtxlst vtxlstGap)
              (setq sttidx 0)
            )
          )
          (repeat (1+ (- endidx sttidx))
            (setq nrmvtxlstGap (cons (car remvtxlst) nrmvtxlstGap))
            (setq remvtxlst (cdr remvtxlst))
          )
          (if (not revpGap) (setq nrmvtxlstGap (reverse nrmvtxlstGap)))
          (setq sttidxGap 0)
        )
      )
      ; 을측 절단 및 절개
      (if (or closedpEul (/= sttidxEul endidxEul))
        (progn
          (setq sttidx sttidxEul)
          (setq endidx endidxEul)
          (if revpEul
            (progn
              (setq sttidx endidxEul)
              (setq endidx sttidxEul)
            )
          )
          (setq remvtxlst vtxlstEul)
          (repeat sttidx
            (setq remvtxlst (cdr remvtxlst))
          )
          (setq nrmvtxlstEul nil)
          (setq endidxEul (- endidx sttidx))
          (if (<= endidxEul 0)
            (progn
              (setq endidxEul (+ endidxEul (1+ j)))
              (foreach yoso remvtxlst
                (setq nrmvtxlstEul (cons yoso nrmvtxlstEul))
              )
              (setq remvtxlst vtxlstEul)
              (setq sttidx 0)
            )
          )
          (repeat (1+ (- endidx sttidx))
            (setq nrmvtxlstEul (cons (car remvtxlst) nrmvtxlstEul))
            (setq remvtxlst (cdr remvtxlst))
          )
          (if (not revpEul) (setq nrmvtxlstEul (reverse nrmvtxlstEul)))
          (setq sttidxEul 0)
        )
      )
      (setq cvhdat (list sttidxGap sttidxEul endidxGap endidxEul))
    )
    (progn
      ; 횡단경계 미확보형: 볼록포 독점측 확보
      (setq oppp prvoppp)
      (if oppp
        (progn
          (setq vtxlst vtxlstEul)
          (setq vtxlen (1+ j))
          (setq closedp closedpEul)
          (setq oppvtx (car vtxlstGap))
          (setq revp revpEul)
        )
        (progn
          (setq vtxlst vtxlstGap)
          (setq vtxlen (1+ i))
          (setq closedp closedpGap)
          (setq oppvtx (car vtxlstEul))
          (setq revp revpGap)
        )
      )
      (setq xv (car oppvtx))
      (setq yv (cadr oppvtx))
      ; 폐합 독점측의 실제 포함관계 판정
      (setq insidep nil)
      (if closedp
        (progn
          (setq vtx0 (last vtxlst))
          (setq x0 (car vtx0))
          (setq y0 (cadr vtx0))
          (foreach yoso vtxlst
            (setq x1 (car yoso))
            (setq y1 (cadr yoso))
            (if (not (eq (> y0 yv) (> y1 yv)))
              (progn
                (setq det (- (* (- x1 x0) (- yv y0)) (* (- y1 y0) (- xv x0))))
                (if (eq (> det 0) (> y1 y0)) (setq insidep (not insidep)))
              )
            )
            (setq x0 x1)
            (setq y0 y1)
          )
        )
      )
      (if insidep
        (progn
          ; 포함형: 외곽측과 내곽측의 방향 통일
          (if oppp
            (setq revpEul (not ccwpEul))
            (setq revpGap ccwpGap)
          )
        )
        (progn
          ; 개방 독점측 또는 폐합 비포함형: 상대측을 수용하는 오목부 탐색
          (setq remcvhlst cvhlst)
          (setq prvvtx (car totvtxlst))
          (setq idx0 (caddr prvvtx))
          (while (and remcvhlst (not insidep))
            (setq nowvtx (car remcvhlst))
            (setq idx1 (caddr nowvtx))
            (setq tmp (abs (- idx1 idx0)))
            (if (and (/= tmp 1) (or (not closedp) (/= tmp (1- vtxlen))))
              (progn
                ; 보간 진행방향 기준 시작·종료 접점
                (if oppp
                  (progn
                    (setq sttidx idx1)
                    (setq endidx idx0)
                  )
                  (progn
                    (setq sttidx idx0)
                    (setq endidx idx1)
                  )
                )
                (if (not closedp) (setq revp (> sttidx endidx)))
                ; 원정점열에서 정방향으로 수집할 구간
                (if revp
                  (progn
                    (setq tmp sttidx)
                    (setq sttidx endidx)
                    (setq endidx tmp)
                  )
                )
                (setq tmp (- endidx sttidx))
                (if (< tmp 0) (setq tmp (+ tmp vtxlen)))
                (setq remvtxlst vtxlst)
                (repeat sttidx
                  (setq remvtxlst (cdr remvtxlst))
                )
                ; 후보영역의 폐합간선부터 내부 판정 및 정점 수집
                (setq vtx2 nowvtx)
                (if (= endidx idx0) (setq vtx2 prvvtx))
                (setq x0 (car vtx2))
                (setq y0 (cadr vtx2))
                (setq chkvtxlst nil)
                (repeat (1+ tmp)
                  (if (not remvtxlst) (setq remvtxlst vtxlst))
                  (setq vtx2 (car remvtxlst))
                  (setq x1 (car vtx2))
                  (setq y1 (cadr vtx2))
                  (if (not (eq (> y0 yv) (> y1 yv)))
                    (progn
                      (setq det (- (* (- x1 x0) (- yv y0)) (* (- y1 y0) (- xv x0))))
                      (if (eq (> det 0) (> y1 y0)) (setq insidep (not insidep)))
                    )
                  )
                  (setq chkvtxlst (cons vtx2 chkvtxlst))
                  (setq remvtxlst (cdr remvtxlst))
                  (setq x0 x1)
                  (setq y0 y1)
                )
              )
            )
            (setq idx0 idx1)
            (setq prvvtx nowvtx)
            (setq remcvhlst (cdr remcvhlst))
          )
          ; 오목부 채택 및 독점측 개방 전환
          (if insidep
            (progn
              (if (not revp) (setq chkvtxlst (reverse chkvtxlst)))
              (if oppp
                (progn
                  (setq nrmvtxlstEul chkvtxlst)
                  (setq nrmclosedpEul nil)
                  (setq revpEul revp)
                )
                (progn
                  (setq nrmvtxlstGap chkvtxlst)
                  (setq nrmclosedpGap nil)
                  (setq revpGap revp)
                )
              )
            )
          )
        )
      )
      ; 절단되지 않은 폐합측의 방향 통일
      (if (and nrmclosedpGap revpGap) (setq nrmvtxlstGap (reverse vtxlstGap)))
      (if (and nrmclosedpEul revpEul) (setq nrmvtxlstEul (reverse vtxlstEul)))
    )
  )
  (list nrmvtxlstGap nrmvtxlstEul nrmclosedpGap nrmclosedpEul
        revpGap revpEul cvhdat
  )
);함수11 defun 종료
;-----------------------------------------------------
;   함수12. hy_GetBktIdxLst4VisiblePath 경로의 가시성 확인 및 통과 버킷목록 확보
(defun hy_GetBktIdxLst4VisiblePath (pnt0 pnt1 mat bktbitarr totstep matgiri hfbktgiri tol Gapp 
                                    prvbktidxlst / vec01 hypsq gyop tolsq bktidxlst haengidx0 
                                    yeolidx0 haengidx1 yeolidx1 haengidxmin haengidxmax 
                                    yeolidxmin yeolidxmax vecinja i j yvmin yvmax xvmin xvmax 
                                    bktopenp bktpnt1 bktpnt2 det1 det2 bktidx chkbit chkvtxpos 
                                    chkedgepos rembktidxlst bktbit bkt chkvtxlst vtxA vec0A 
                                    det01A chkedgelst edge vtxB)
  (setq vec01 (hy_ChaVec2d pnt1 pnt0))
  (setq hypsq (hy_Dot2d vec01 vec01))
  (setq tolsq (* tol tol (min 100.0 hypsq)))
  (setq gyop nil)
  (if Gapp
    (progn
      (setq chkbit 1)
      (setq chkvtxpos 1)
      (setq chkedgepos 3)
    )
    (progn
      (setq chkbit 2)
      (setq chkvtxpos 2)
      (setq chkedgepos 4)
    )
  )
  (if prvbktidxlst
    (setq bktidxlst prvbktidxlst)
    (progn
      (setq haengidx0 (fix (/ (+ (cadr pnt0) (* 0.5 matgiri)) (* 2 hfbktgiri))))
      (setq yeolidx0 (fix (/ (+ (car pnt0) (* 0.5 matgiri)) (* 2 hfbktgiri))))
      (setq haengidx1 (fix (/ (+ (cadr pnt1) (* 0.5 matgiri)) (* 2 hfbktgiri))))
      (setq yeolidx1 (fix (/ (+ (car pnt1) (* 0.5 matgiri)) (* 2 hfbktgiri))))
      (setq haengidxmin (max 0 (min haengidx0 haengidx1)))
      (setq haengidxmax (min (1- totstep) (max haengidx0 haengidx1)))
      (setq yeolidxmin (max 0 (min yeolidx0 yeolidx1)))
      (setq yeolidxmax (min (1- totstep) (max yeolidx0 yeolidx1)))
      (setq vecinja (* (car vec01) (cadr vec01)))
      (setq i haengidxmin)
      (while (and (not gyop) (<= i haengidxmax))
        (setq yvmin (* (- (* 2 i) totstep) hfbktgiri))
        (setq yvmax (* (- (* 2 (1+ i)) totstep) hfbktgiri))
        (setq j yeolidxmin)
        (while (and (not gyop) (<= j yeolidxmax))
          (setq xvmin (* (- (* 2 j) totstep) hfbktgiri))
          (setq xvmax (* (- (* 2 (1+ j)) totstep) hfbktgiri))
          (setq bktopenp nil)
          (cond
            ((= vecinja 0)
             (setq bktopenp T)
            )
            ((< vecinja 0)
             (progn
               (setq bktpnt1 (list xvmin yvmin))
               (setq bktpnt2 (list xvmax yvmax))
               (setq det1 (hy_Det2d vec01 (hy_ChaVec2d bktpnt1 pnt0)))
               (setq det2 (hy_Det2d vec01 (hy_ChaVec2d bktpnt2 pnt0)))
               (if (or (< (* det1 det2) 0) (= det1 0))
                 (setq bktopenp T)
               )
            ))
            (T
             (progn
               (setq bktpnt1 (list xvmin yvmax))
               (setq bktpnt2 (list xvmax yvmin))
               (setq det1 (hy_Det2d vec01 (hy_ChaVec2d bktpnt1 pnt0)))
               (setq det2 (hy_Det2d vec01 (hy_ChaVec2d bktpnt2 pnt0)))
               (if (< (* det1 det2) 0)
                 (setq bktopenp T)
               )
            ))
          )
          (if bktopenp
            (progn
              (setq bktidx (+ (* i totstep) j))
              (setq bktidxlst (cons bktidx bktidxlst))
              (setq bktbit (vlax-safearray-get-element bktbitarr bktidx))
              (if (> (logand bktbit chkbit) 0)
                (progn
                  (setq bkt (nth j (nth i mat)))
                  (setq chkvtxlst (nth chkvtxpos bkt))
                  (while (and chkvtxlst (not gyop))
                    (setq vtxA (car chkvtxlst))
                    (setq vec0A (hy_ChaVec2d vtxA pnt0))
                    (setq det01A (hy_Det2d vec01 vec0A))
                    (if (and (<= (* det01A det01A) tolsq)
                             (< 0 (hy_Dot2d vec01 vec0A) hypsq))
                      (setq gyop T)
                    )
                    (setq chkvtxlst (cdr chkvtxlst))
                  )
                  (setq chkedgelst (nth chkedgepos bkt))
                  (while (and chkedgelst (not gyop))
                    (setq edge (car chkedgelst))
                    (setq vtxA (car edge))
                    (setq vtxB (hy_HapVec2d vtxA (cadr edge)))
                    (if (hy_JinGyop pnt0 pnt1 vtxA vtxB 1e-10)
                      (setq gyop T)
                    )
                    (setq chkedgelst (cdr chkedgelst))
                  )
                )
              )
            )
          )
          (setq j (1+ j))
        )
        (setq i (1+ i))
      )
    )
  )
  (if prvbktidxlst
    (progn
      (setq rembktidxlst prvbktidxlst)
      (while (and rembktidxlst (not gyop))
        (setq bktidx (car rembktidxlst))
        (setq i (/ bktidx totstep))
        (setq j (rem bktidx totstep))
        (setq bktbit (vlax-safearray-get-element bktbitarr bktidx))
        (if (> (logand bktbit chkbit) 0)
          (progn
            (setq bkt (nth j (nth i mat)))
            (setq chkvtxlst (nth chkvtxpos bkt))
            (while (and chkvtxlst (not gyop))
              (setq vtxA (car chkvtxlst))
              (setq vec0A (hy_ChaVec2d vtxA pnt0))
              (setq det01A (hy_Det2d vec01 vec0A))
              (if (and (<= (* det01A det01A) tolsq)
                       (< 0 (hy_Dot2d vec01 vec0A) hypsq))
                (setq gyop T)
              )
              (setq chkvtxlst (cdr chkvtxlst))
            )
            (setq chkedgelst (nth chkedgepos bkt))
            (while (and chkedgelst (not gyop))
              (setq edge (car chkedgelst))
              (setq vtxA (car edge))
              (setq vtxB (hy_HapVec2d vtxA (cadr edge)))
              (if (hy_JinGyop pnt0 pnt1 vtxA vtxB 1e-10)
                (setq gyop T)
              )
              (setq chkedgelst (cdr chkedgelst))
            )
          )
        )
        (setq rembktidxlst (cdr rembktidxlst))
      )
    )
  )
  (if gyop
    nil
    bktidxlst
  )
);함수12 defun 종료
;-----------------------------------------------------
;   함수13. hy_GetBeforePath 기존 경로의 도착점을 이용한 누락경로 복원
(defun hy_GetBeforePath (vtx path mat bktbitarr totstep matgiri hfbktgiri tol oppp /
                         idx0 pnt0 oppidx oppwgt pnt1 bktidxlst vec01 hypsq)
  (setq idx0 (caddr vtx))
  (setq pnt0 (list (car vtx) (cadr vtx)))
  (if oppp
    (progn
      (setq oppidx (car path))
      (setq oppwgt (nth 2 path))
      (setq pnt1 (nth 4 path))
    )
    (progn
      (setq oppidx (cadr path))
      (setq oppwgt (nth 3 path))
      (setq pnt1 (nth 5 path))
    )
  )
  (setq bktidxlst (hy_GetBktIdxLst4VisiblePath pnt0 pnt1 mat bktbitarr totstep 
                                               matgiri hfbktgiri tol (not oppp) nil
                  )
  )
  (if (and bktidxlst
           (hy_GetBktIdxLst4VisiblePath pnt0 pnt1 mat bktbitarr totstep 
                                        matgiri hfbktgiri tol oppp bktidxlst
           )
      )
    (progn
      (setq vec01 (hy_ChaVec2d pnt1 pnt0))
      (setq hypsq (hy_Dot2d vec01 vec01))
      (if oppp
        (list oppidx idx0 oppwgt 0.0 pnt1 pnt0 hypsq bktidxlst)
        (list idx0 oppidx 0.0 oppwgt pnt0 pnt1 hypsq bktidxlst)
      )
    )
  )
);함수13 defun 종료
;-----------------------------------------------------
;   함수14. hy_GetShortPath2VtxLst 최근접 경로 탐색 및 자기측 가시성 확인
(defun hy_GetShortPath2VtxLst (vtx mat bktbitarr totstep matgiri hfbktgiri tol oppp /
                               x0 y0 idx0 pnt0 haengidx0 yeolidx0 haengidxmax haengidxmin 
                               yeolidxmax yeolidxmin vtxpos edgepos oppbit bkt nowcen dx dy 
                               Wdist Edist Sdist Ndist nowmindist flag i j mindist minhypsq 
                               minidx minwgt minpnt bktbit oppvtxlst oppedgelst vec0O hypsq 
                               vtxA vecAB vecA0 wgt perppnt expandbit bktjusolst bktidxlst)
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
      (setq oppbit 1)
    )
    (progn
      (setq vtxpos 2)
      (setq edgepos 4)
      (setq oppbit 2)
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
      (setq bktidxlst (hy_GetBktIdxLst4VisiblePath pnt0 minpnt mat bktbitarr totstep
                                                   matgiri hfbktgiri tol (not oppp) nil
                      )
      )
      (if bktidxlst
        (if oppp
          (list minidx idx0 minwgt 0.0 minpnt pnt0 minhypsq bktidxlst)
          (list idx0 minidx 0.0 minwgt pnt0 minpnt minhypsq bktidxlst)
        )
      )
    )
    (progn
      (princ "\nWow! 어떻게 된 케이스인지 보고좀 해주세요. hogiyo95@gmail.com")
      nil
    )
  ); end of if mindist
);함수14 defun 종료
;-----------------------------------------------------
;   함수15. hy_MergeOppPathLst 상대경로의 내부 교차검사 및 방향각에 따른 병합
(defun hy_MergeOppPathLst (orgpathlstGap orgpathlstEul vtxlstGap vtxlstEul closedpGap closedpEul
                           bktpatharrarr pathdatarr oppp / ownvtxlst ownclosedp ownidxpos oppidxpos 
                           ownwgtpos oppwgtpos ownpntpos opppntpos pathidxinja remownpathlst 
                           remopppathlst pathidxarr pathidx chkpntGap chkpntEul pendpntGap pendpntEul 
                           gyop pathidxlst ticka tickb grplst pendopppath pendowntick pendopptick 
                           nowownpath nowopptick nowgrp soondeq yeokdeq remownvtxlst ownvtxidx 
                           cheotvtx prvvtx owntick ownpnt angstt angend i vtxA vtxB pntprv pntnxt 
                           angpairlst ang soonlst yeoklst bodydeq sttdeq enddeq remnum header footer 
                           headernum footernum flag stat nowpair nownum headerp body)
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
  ; 그룹 구축
  (setq grplst nil)
  (while remopppathlst
    (setq pendopppath (car remopppathlst))
    (setq pendowntick (+ (nth ownidxpos pendopppath) (nth ownwgtpos pendopppath)))
    (while (and remownpathlst
                (< (nth ownidxpos (car remownpathlst)) pendowntick)
           )
      (setq nowownpath (car remownpathlst))
      (setq grplst (cons (list (nth ownidxpos nowownpath) nowownpath) grplst))
      (setq remownpathlst (cdr remownpathlst))
    )
    (setq nowgrp nil)
    (setq nowownpath nil)
    (if (and remownpathlst
             (= (nth ownidxpos (car remownpathlst)) pendowntick)
        )
      (progn
        (setq nowownpath (car remownpathlst))
        (setq nowopptick (+ (nth oppidxpos nowownpath)
                            (nth oppwgtpos nowownpath)
                         )
        )
        (setq nowgrp (list nowownpath))
        (setq remownpathlst (cdr remownpathlst))
      )
    )
    (while (and remopppathlst
                (= (+ (nth ownidxpos (car remopppathlst))
                      (nth ownwgtpos (car remopppathlst))
                   )
                   pendowntick
                )
           )
      (setq pendopppath (car remopppathlst))
      (setq pendopptick (+ (nth oppidxpos pendopppath) (nth oppwgtpos pendopppath)))
      (if (not (and nowownpath (= nowopptick pendopptick)))
        (progn
          (setq pendpntGap (nth 4 pendopppath))
          (setq pendpntEul (nth 5 pendopppath))
          (setq gyop nil)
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
          ; 원본 자기측 경로와 내부 교차검사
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
            (setq gyop (hy_JinGyop pendpntGap pendpntEul chkpntGap chkpntEul 1e-10))
            (setq pathidxlst (cdr pathidxlst))
          )
          (if (not gyop)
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
  (foreach yoso remownpathlst
    (setq grplst (cons (list (nth ownidxpos yoso) yoso) grplst))
  )
  (setq grplst (reverse grplst))
  ; 그룹별 path 정렬
  (setq soondeq nil)
  (setq yeokdeq nil)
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
    (setq ownpnt (nth ownpntpos (car nowgrp)))
    (setq angstt nil)
    (setq angend nil)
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
      ((and pntprv pntnxt)
       (progn
         (setq angstt (angle ownpnt pntprv))
         (setq angend (rem (+ (- (angle ownpnt pntnxt) angstt)
                             (* 2.0 pi)
                          )
                          (* 2.0 pi)
                      )
         )
      ))
      (pntprv
       (progn
         (setq angstt (angle ownpnt pntprv))
         (setq angend pi)
      ))
      (pntnxt
       (progn
         (setq angstt (rem (+ (angle ownpnt pntnxt) pi) (* 2.0 pi)))
         (setq angend pi)
      ))
    )
    (setq angpairlst nil)
    (foreach path nowgrp
      (setq ang (rem (+ (- (angle ownpnt (nth opppntpos path)) angstt)
                        (* 2.0 pi)
                     )
                     (* 2.0 pi)
                )
      )
      (setq angpairlst (cons (list ang path) angpairlst))
    )
    (setq angpairlst (vl-sort angpairlst '(lambda (a b) (< (car a) (car b)))))
    (setq soonlst nil)
    (setq yeoklst nil)
    (foreach yoso angpairlst
      (if (< (car yoso) angend)
        (setq soonlst (cons (cadr yoso) soonlst))
        (setq yeoklst (cons (cadr yoso) yeoklst))
      )
    )
    (if soonlst
      (setq soondeq (cons (cons owntick (reverse soonlst)) soondeq))
    )
    (if yeoklst
      (setq yeokdeq (cons (cons owntick yeoklst) yeokdeq))
    )
  )
  (setq soondeq (reverse soondeq))
  (setq yeokdeq (reverse yeokdeq))
  ; 중앙부 및 단부 조립대상 결정
  (if oppp
    (progn
      (setq bodydeq yeokdeq)
      (setq sttdeq soondeq)
    )
    (progn
      (setq bodydeq soondeq)
      (setq sttdeq yeokdeq)
    )
  )
  (setq remnum (length sttdeq))
  (setq enddeq (reverse sttdeq))
  (setq header nil)
  (setq footer nil)
  (setq headernum 0)
  (setq footernum (1- (length ownvtxlst)))
  (setq flag nil)
  (setq stat T)
  (while (and (> remnum 0) (not flag))
    (if stat
      (setq nowpair (car sttdeq))
      (setq nowpair (car enddeq))
    )
    (setq nownum (car nowpair))
    (setq headerp (<= (- nownum headernum) (- footernum nownum)))
    (if (eq stat headerp)
      (progn
        (if stat
          (progn
            (setq header (cons (cdr nowpair) header))
            (setq headernum nownum)
            (setq sttdeq (cdr sttdeq))
          )
          (progn
            (setq footer (cons (cdr nowpair) footer))
            (setq footernum nownum)
            (setq enddeq (cdr enddeq))
          )
        )
        (setq remnum (1- remnum))
        (setq stat (not stat))
      )
      (setq flag T)
    )
  )
  (if flag
    (if headerp
      (repeat remnum
        (setq header (cons (cdar sttdeq) header))
        (setq sttdeq (cdr sttdeq))
      )
      (repeat remnum
        (setq footer (cons (cdar enddeq) footer))
        (setq enddeq (cdr enddeq))
      )
    )
  )
  (setq header (apply 'append (reverse header)))
  (setq body (apply 'append (mapcar 'cdr bodydeq)))
  (setq footer (apply 'append footer))
  (append (reverse header) body (reverse footer))
);함수15 defun 종료
;-----------------------------------------------------
;   함수16. hy_GetDanbuPathLst 횡단경계에 따른 단부 보간경로 보강
(defun hy_GetDanbuPathLst (prvpath ownvtxlst ownbndvtx oppbndvtx mat bktbitarr
                           totstep matgiri hfbktgiri tol oppp endp /
                           ownidxpos oppidxpos ownidx owntick opppnt
                           ownendp oppendp vec hypsq idxmin idxmax remvtxlst
                           oppidx oppwgt endpathlst vtx pntA pntB wgt
                           bktidxlst vecAB path)
  (if oppp
    (setq ownidxpos 1)
    (setq ownidxpos 0)
  )
  (setq oppidxpos (- 1 ownidxpos))
  (setq ownidx (caddr ownbndvtx))
  (setq owntick (+ (nth ownidxpos prvpath) (nth (+ ownidxpos 2) prvpath)))
  (setq opppnt (nth (+ oppidxpos 4) prvpath))
  (setq ownendp (= owntick ownidx))
  (setq oppendp (BeSuitPnt opppnt oppbndvtx tol))
  (setq endpathlst nil)
  (if (not (and ownendp oppendp))
    (progn
      (setq vec (hy_ChaVec2d oppbndvtx ownbndvtx))
      (setq hypsq (hy_Dot2d vec vec))
      (if ownendp
        (progn
          (setq remvtxlst (list ownbndvtx))
          (setq idxmax ownidx)
        )
        (progn
          (if endp
            (progn
              (setq idxmin (1+ (fix owntick)))
              (setq idxmax ownidx)
            )
            (progn
              (setq idxmin ownidx)
              (setq idxmax (fix owntick))
              (if (= idxmax owntick)
                (setq idxmax (1- idxmax))
              )
            )
          )
          (setq remvtxlst ownvtxlst)
          (repeat idxmin
            (setq remvtxlst (cdr remvtxlst))
          )
        )
      )
      (if oppendp
        (progn
          (setq oppidx (nth oppidxpos prvpath))
          (setq oppwgt (nth (+ oppidxpos 2) prvpath))
        )
      )
      (while (and remvtxlst (<= (caddr (car remvtxlst)) idxmax))
        (setq vtx (car remvtxlst))
        (setq pntA (list (car vtx) (cadr vtx)))
        (if oppendp
          (setq pntB opppnt)
          (progn
            (setq wgt (/ (hy_Dot2d vec (hy_ChaVec2d opppnt pntA)) hypsq))
            (setq pntB (hy_HapVec2d pntA (hy_SclVec2d vec wgt)))
          )
        )
        (if (not ownendp)
          (setq bktidxlst (hy_GetBktIdxLst4VisiblePath pntA pntB mat bktbitarr 
                                                       totstep matgiri hfbktgiri 
                                                       tol (not oppp) nil
                          )
          )
        )
        (if (or ownendp
                (and bktidxlst
                     (hy_GetBktIdxLst4VisiblePath pntA pntB mat bktbitarr 
                                                  totstep matgiri hfbktgiri 
                                                  tol oppp bktidxlst
                     )
                )
            )
          (progn
            (setq vecAB (hy_ChaVec2d pntB pntA))
            (if oppp
              (setq path (list oppidx (caddr vtx) oppwgt 0.0 pntB pntA
                               (hy_Dot2d vecAB vecAB) bktidxlst
                         )
              )
              (setq path (list (caddr vtx) oppidx 0.0 oppwgt pntA pntB
                               (hy_Dot2d vecAB vecAB) bktidxlst
                         )
              )
            )
            (setq endpathlst (cons path endpathlst))
          )
        )
        (setq remvtxlst (cdr remvtxlst))
      )
    )
  )
  (reverse endpathlst)
);함수16 defun 종료

;-----------------------------------------------------
; 메인명령어설정
;-----------------------------------------------------
(defun c:CNT (/ *error* osm blm dym cmd tol undop CNTss entGap entdatGap entEul entdatEul 
              noudnum vtxlstGap vtxlstEul closedpGap closedpEul dat70 polybit revpGap revpEul 
              boardrec cvhdat pntGap minhypsq minidxEul i remvtxlstEul vtx nxtvtx vec hypsq 
              wgt pntEul header footer xvlst yvlst xvmin xvmax yvmin yvmax gijunxv gijunyv 
              edgelstGap edgelstEul vtxlenGap vtxlenEul xvgiri yvgiri matgiri sejb totstep 
              bktgiri hfbktgiri bktbitarr mat bktcenyv haeng haengvtxlstGap haengvtxlstEul
              haengedgelstGap haengedgelstEul yv1 yv2 j bktcenxv bktvtxlstGap bktvtxlstEul 
              bktedgelstGap bktedgelstEul xv1 xv2 vecinja bktpnt1 bktpnt2 det1 det2 bktbit 
              bkt bktpatharrarr bktpathpairlst pathlstGap cheotopptick prvopptick 
              cheotholdvtxlst holdvtxlst prvpath path nowopptick beforepath pathidx pathlstEul 
              bktidx pathidxlst pathidxarr pathdatarr orgpathlstGap orgpathlstEul idxGap idxEul 
              elevGap elevEul invnoudnum noudelev noudclosedp noudcons nowelev noudwgtGap 
              noudwgtEul noudpathlst noudrevp noudvtxlst sttvtxGap sttvtxEul endvtxGap 
              endvtxEul)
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

  ; 과정03. 두 등고선의 2D정점리스트 확보 및 정규화
  (setq vtxlstGap (GetPolyVtx entdatGap))
  (setq vtxlstEul (GetPolyVtx entdatEul))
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
  (setq boardrec (hy_NormalizeBoard vtxlstGap vtxlstEul closedpGap closedpEul))
  (setq vtxlstGap (nth 0 boardrec))
  (setq vtxlstEul (nth 1 boardrec))
  (setq closedpGap (nth 2 boardrec))
  (setq closedpEul (nth 3 boardrec))
  (setq revpGap (nth 4 boardrec))
  (setq revpEul (nth 5 boardrec))
  (setq cvhdat (nth 6 boardrec))
  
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
  (setq xvgiri (- xvmax xvmin))
  (setq yvgiri (- yvmax yvmin))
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
    (setq yvmin (* (- (* 2 i) totstep) hfbktgiri))
    (setq yvmax (* (- (* 2 (1+ i)) totstep) hfbktgiri))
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
      (setq xvmin (* (- (* 2 j) totstep) hfbktgiri))
      (setq xvmax (* (- (* 2 (1+ j)) totstep) hfbktgiri))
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
  
  ; 과정05. 양측 등고선의 보간경로 확보
  (setq bktpatharrarr (vlax-make-safearray vlax-vbVariant (cons 0 (1- (* totstep totstep)))))
  (setq bktpathpairlst nil)
  (setq pathlstGap nil)
  (setq cheotopptick nil)
  (setq prvopptick nil)
  (setq cheotholdvtxlst nil)
  (setq holdvtxlst nil)
  (setq prvpath nil)
  (foreach yoso vtxlstGap
    (setq path (hy_GetShortPath2VtxLst yoso mat bktbitarr totstep matgiri hfbktgiri tol nil))
    (if path
      (progn
        (setq nowopptick (+ (cadr path) (nth 3 path)))
        (cond
          ((not prvopptick)
           (progn
             (setq cheotopptick nowopptick)
             (if closedpGap
               (setq cheotholdvtxlst holdvtxlst)
             )
          ))
          ((= prvopptick nowopptick)
           (foreach vtx (reverse holdvtxlst)
             (setq beforepath (hy_GetBeforePath vtx path mat bktbitarr totstep matgiri hfbktgiri tol nil))
             (if beforepath
               (progn
                 (setq pathlstGap (cons beforepath pathlstGap))
                 (setq pathidx (1+ (car beforepath)))
                 (foreach bktidx (nth 7 beforepath)
                   (setq bktpathpairlst (cons (list bktidx pathidx) bktpathpairlst))
                 )
               )
             )
          ))
        )
        (setq holdvtxlst nil)
        (setq prvopptick nowopptick)
        (setq prvpath path)
        (setq pathlstGap (cons path pathlstGap))
        (setq pathidx (1+ (car path)))
        (foreach bktidx (nth 7 path)
          (setq bktpathpairlst (cons (list bktidx pathidx) bktpathpairlst))
        )
      )
      (setq holdvtxlst (cons yoso holdvtxlst))
    )
  )
  (if (and closedpGap (= cheotopptick prvopptick))
    (progn
      (foreach vtx (reverse holdvtxlst)
        (setq beforepath (hy_GetBeforePath vtx prvpath mat bktbitarr totstep matgiri hfbktgiri tol nil))
        (if beforepath
          (progn
            (setq pathlstGap (cons beforepath pathlstGap))
            (setq pathidx (1+ (car beforepath)))
            (foreach bktidx (nth 7 beforepath)
              (setq bktpathpairlst (cons (list bktidx pathidx) bktpathpairlst))
            )
          )
        )
      )
      (setq pathlstGap (reverse pathlstGap))
      (foreach vtx cheotholdvtxlst
        (setq beforepath (hy_GetBeforePath vtx prvpath mat bktbitarr totstep matgiri hfbktgiri tol nil))
        (if beforepath
          (progn
            (setq pathlstGap (cons beforepath pathlstGap))
            (setq pathidx (1+ (car beforepath)))
            (foreach bktidx (nth 7 beforepath)
              (setq bktpathpairlst (cons (list bktidx pathidx) bktpathpairlst))
            )
          )
        )
      )
    )
    (setq pathlstGap (reverse pathlstGap))
  )
  (setq pathlstEul nil)
  (setq cheotopptick nil)
  (setq prvopptick nil)
  (setq cheotholdvtxlst nil)
  (setq holdvtxlst nil)
  (setq prvpath nil)
  (foreach yoso vtxlstEul
    (setq path (hy_GetShortPath2VtxLst yoso mat bktbitarr totstep matgiri hfbktgiri tol T))
    (if path
      (progn
        (setq nowopptick (+ (car path) (nth 2 path)))
        (cond
          ((not prvopptick)
           (progn
             (setq cheotopptick nowopptick)
             (if closedpEul
               (setq cheotholdvtxlst holdvtxlst)
             )
          ))
          ((= prvopptick nowopptick)
           (foreach vtx (reverse holdvtxlst)
             (setq beforepath (hy_GetBeforePath vtx path mat bktbitarr totstep matgiri hfbktgiri tol T))
             (if beforepath
               (progn
                 (setq pathlstEul (cons beforepath pathlstEul))
                 (setq pathidx (- (1+ (cadr beforepath))))
                 (foreach bktidx (nth 7 beforepath)
                   (setq bktpathpairlst (cons (list bktidx pathidx) bktpathpairlst))
                 )
               )
             )
          ))
        )
        (setq holdvtxlst nil)
        (setq prvopptick nowopptick)
        (setq prvpath path)
        (setq pathlstEul (cons path pathlstEul))
        (setq pathidx (- (1+ (cadr path))))
        (foreach bktidx (nth 7 path)
          (setq bktpathpairlst (cons (list bktidx pathidx) bktpathpairlst))
        )
      )
      (setq holdvtxlst (cons yoso holdvtxlst))
    )
  )
  (if (and closedpEul (= cheotopptick prvopptick))
    (progn
      (foreach vtx (reverse holdvtxlst)
        (setq beforepath (hy_GetBeforePath vtx prvpath mat bktbitarr totstep matgiri hfbktgiri tol T))
        (if beforepath
          (progn
            (setq pathlstEul (cons beforepath pathlstEul))
            (setq pathidx (- (1+ (cadr beforepath))))
            (foreach bktidx (nth 7 beforepath)
              (setq bktpathpairlst (cons (list bktidx pathidx) bktpathpairlst))
            )
          )
        )
      )
      (setq pathlstEul (reverse pathlstEul))
      (foreach vtx cheotholdvtxlst
        (setq beforepath (hy_GetBeforePath vtx prvpath mat bktbitarr totstep matgiri hfbktgiri tol T))
        (if beforepath
          (progn
            (setq pathlstEul (cons beforepath pathlstEul))
            (setq pathidx (- (1+ (cadr beforepath))))
            (foreach bktidx (nth 7 beforepath)
              (setq bktpathpairlst (cons (list bktidx pathidx) bktpathpairlst))
            )
          )
        )
      )
    )
    (setq pathlstEul (reverse pathlstEul))
  )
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

  (princ (strcat "\n생성경로 수: 갑 " (itoa (length pathlstGap)) "개, 을 " (itoa (length pathlstEul)) "개"))
  (princ "\n과정05. 양측 등고선의 보간경로 확보 완료")
  
  ; 과정06. 양측 보간경로의 상호병합 및 단부 보강
  (setq orgpathlstGap pathlstGap)
  (setq orgpathlstEul pathlstEul)
  (setq pathlstGap (hy_MergeOppPathLst orgpathlstGap orgpathlstEul vtxlstGap vtxlstEul
                                       closedpGap closedpEul bktpatharrarr pathdatarr 
                                       nil
                    )
  )
  (setq pathlstEul (hy_MergeOppPathLst orgpathlstGap orgpathlstEul vtxlstGap vtxlstEul
                                       closedpGap closedpEul bktpatharrarr pathdatarr 
                                       T
                    )
  )
  ; 단부 보간경로 보강
  (if cvhdat
    (progn
      (setq sttvtxGap (nth (nth 0 cvhdat) vtxlstGap))
      (setq sttvtxEul (nth (nth 1 cvhdat) vtxlstEul))
      (setq endvtxGap (nth (nth 2 cvhdat) vtxlstGap))
      (setq endvtxEul (nth (nth 3 cvhdat) vtxlstEul))
      (setq pathlstGap (append (hy_GetDanbuPathLst (car pathlstGap) vtxlstGap
                                                   sttvtxGap sttvtxEul mat bktbitarr
                                                   totstep matgiri hfbktgiri tol nil nil
                               )
                               pathlstGap
                               (hy_GetDanbuPathLst (last pathlstGap) vtxlstGap
                                                   endvtxGap endvtxEul mat bktbitarr
                                                   totstep matgiri hfbktgiri tol nil T
                               )
                       )
      )
      (setq pathlstEul (append (hy_GetDanbuPathLst (car pathlstEul) vtxlstEul
                                                   sttvtxEul sttvtxGap mat bktbitarr
                                                   totstep matgiri hfbktgiri tol T nil
                               )
                               pathlstEul
                               (hy_GetDanbuPathLst (last pathlstEul) vtxlstEul
                                                   endvtxEul endvtxGap mat bktbitarr
                                                   totstep matgiri hfbktgiri tol T T
                               )
                       )
      )
    )
  )
  (princ (strcat "\n이제, 갑 " (itoa (length pathlstGap)) "개, 을 " (itoa (length pathlstEul)) "개."))
  (princ "\n과정06. 양측 보간경로의 상호병합 완료")
  
  ; 과정09. 구간 분할 수에 따른 새 등고선 생성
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
    (princ (strcat "\n과정09. " (itoa i) "/" (itoa noudnum) "지점의 가짜등고선 생성완료"))
  )

  ; 과정10. 명령이행 고지 및 하이라이트 제거
  (redraw entGap 4)
  (redraw entEul 4)
  (setq CNTss (cadr (sssetfirst nil CNTss)))
  (setvar "OSMODE" osm)
  (setvar "BLIPMODE" blm)
  (setvar "DYNMODE" dym)
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ (strcat "\n따라단! 등고선 " (itoa noudnum) "분할 보간완료"))
  (princ)
); defun 종료

(princ)