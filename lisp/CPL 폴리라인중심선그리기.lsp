;=====================================================
;  CPL 폴리라인중심선그리기
;  만든이 김호영 (@hogiyo95)

;  두 개의 폴리선의 중심선을 그립니다.
;  먼저 선택한 폴리선이 기준이 됩니다.
;  두 폴리선의 모든 정점에서 최단거리를 계산하여
;  그 중점을 잇는 방식으로 설계했습니다.
;  'CPL'를 입력하면 작동합니다.

;  제작: 2024.05.01
;=====================================================

; 작동과정 (명령창 "CPL" 입력)
    ; 과정01. 사용자로부터 두 폴리선 확보
    ; 과정02. 두 폴리선의 2D정점리스트 확보
    ; 과정03. 각 정점에서 상대폴리선에 닿는 최단경로 저장
    ;         1) 모든 점과 점, 점과 선분사이의 거리계산
    ;         2) 경로가 정점이 속한 폴리선과 교차시 제외
    ;         3) 각각의 폴리선에서 그은 시종점을 리스트화 
    ;         4) 시종점의 순서를 뒤집어 따로 저장
    ; 과정04. 반대편에서 그은 수선의 발 정점리스트에 추가
    ; 과정05. 최단경로리스트에 역순리스트요소 병합
    ; 과정06. 두 폴리선의 중심선 생성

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
;   함수03. ArrangeList 리스트에 요소 끼워넣거나 제외하기
(defun ArrangeList (ListW target funcd listmem / ListB ListF)
  (if funcd
    (progn ;ADDBEFORE
      (setq ListB (member listmem ListW))
      (setq ListB (cons target ListB))
      (setq ListF (reverse (cdr (member listmem (reverse ListW)))))      
    )
    (progn ;ADDAFTER
      (setq ListB (cdr (member listmem ListW)))
      (setq ListB (cons target ListB))
      (setq ListF (reverse (member listmem (reverse ListW))))
    )
  )
  (append ListF ListB)
);함수03 defun 종료
;-----------------------------------------------------
;   함수04. P2Ldist 점과직선사이의거리와 수선의발 구하기
(defun P2LdistExpt (x0 y0 x1 y1 x2 y2 / giulgi sangsu xp yp distEx)
  (setq giulgi (/ (- y2 y1) (float (- x2 x1))))
  (setq sangsu (- y1 (* giulgi x1)))
  (cond
    ((= giulgi 1)
     (progn
       (setq xp (/ (- (+ x0 y0) sangsu) (float 2)))
       (setq yp (+ sangsu xp))
       (setq distEx (+ (expt (- xp x0) 2) (expt (- yp y0) 2)))
     ))
    ((= giulgi 0)
     (progn
       (setq xp (+ x0 sangsu))
       (setq yp sangsu)
       (setq distEx (abs (- yp y0)))
     ))
    ((= giulgi -1)
     (progn
       (setq xp (/ (+ (- x0 y0) sangsu) (float 2)))
       (setq yp (- sangsu xp))
       (setq distEx (+ (expt (- xp x0) 2) (expt (- yp y0) 2)))
     ))
    (T
     (progn
       (setq xp (/ (+ x0 (* giulgi (- y0 sangsu))) (float (1+ (expt giulgi 2)))))
       (setq yp (+ (* giulgi xp) sangsu))
       (setq distEx (+ (expt (- xp x0) 2) (expt (- yp y0) 2)))
     ))    
  )
  (list distEx xp yp)
);함수04 defun 종료
;-----------------------------------------------------
;   함수05. GetNearestVtx 정점에 근접한 상대폴리선의 정점 획득 
(defun GetNearestVtx (Vtx VLst / i sdist ingVtx distEx NrVtx)
  (setq sdist 1e308)
  (setq i 0)
  (setq x0 (car Vtx))
  (setq y0 (cadr Vtx))
  (repeat (length VLst)
    (setq ingVtx (nth i VLst))
    (setq i (1+ i))
    (setq distEx (+ (expt (- (car ingVtx) x0) 2) (expt (- (cadr ingVtx) y0) 2)))
    (if (< distEx sdist)
      (progn
        (setq sdist distEx)
        (setq NrVtx ingVtx)
      )
    )
  )
  (list sdist NrVtx)
);함수05 defun 종료
;-----------------------------------------------------
;   함수06. GetPerpointVtx 정점에 근접한 상대폴리선상의 수선의발 획득  
(defun GetPerpointVtx (Vtx VLst / sdist dist xp yp x0 y0 
                       i ingV1 ingV2 x1 y1 x2 y2 
                       distdat Perpnt Pnt1)
  (setq sdist 1e308);최소거리 초기값 무한대로 설정
  (setq dist sdist)
  (setq xp 0.0)
  (setq yp 0.0)
  (setq x0 (car Vtx));정점의 x좌표
  (setq y0 (cadr Vtx));정점의 y좌표
  (setq ingV2 (car VLst));repeat 진입전 초기값설정
  (setq x2 (car ingV2))
  (setq y2 (cadr ingV2))
  (setq i 0)
  (repeat (1- (length VLst))
    (setq i (1+ i))
    (setq ingV1 ingV2)
    (setq x1 x2)
    (setq y1 y2)
    (setq ingV2 (nth i VLst))
    (setq x2 (car ingV2))
    (setq y2 (cadr ingV2))
    (if (= x1 x2)
      (progn
        (setq xp x1)
        (setq yp y0)
        (if (SaigapCheck yp y1 y2)
          (setq dist (abs (- xp x0)))
          (setq dist 1e308)
        )
      ); x축 변화량이 0일 경우
      (progn
        (setq distdat (P2LdistExpt x0 y0 x1 y1 x2 y2))
        (setq dist (car distdat))
        (setq xp (cadr distdat))
        (setq yp (caddr distdat))
        (if (not (SaigapCheck xp x1 x2))
          (setq dist 1e308)
        )
      )
    )
    (if (< dist sdist)
      (progn
        (setq sdist dist)
        (setq Perpnt (list xp yp))
        ;(setq Pnt1 (list x1 y1))
      )
    )
  )
  (list sdist Perpnt)
);함수06 defun 종료
;----------------------------------------------------- 
;   함수07. L2LInterCheck 선분과 선분의 교차여부 확인
(defun L2LInterCheck (p1 p2 pp pn / case12 gyo VtxCK 
                      x1 y1 x2 y2 xp yp xn yn 
                      giul12 sang12 giulpn sangpn xi yi)
  (setq gyo nil)
  (setq VtxCk nil)
  (setq x1 (car p1))
  (setq y1 (cadr p1))
  (setq x2 (car p2))
  (setq y2 (cadr p2))
  (setq xp (car pp))
  (setq yp (cadr pp))
  (setq xn (car pn))
  (setq yn (cadr pn))
  (cond
    ((= x1 x2) (cond     
      ((= xp xn) (if (= x1 xp) (setq gyo T)))
      ((= yp yn)
       (if (SaigapCheck x1 xp xn)
         (if (SaigapCheck yp y1 y2) (setq gyo T))             
      ))
      (T 
       (if (SaigapCheck x1 xp xn)
         (progn
           (setq giulpn (/ (- yn yp) (float (- xn xp))))
           (setq sangpn (- yp (* giulpn xp)))
           (setq yi (+ (* giulpn x1) sangpn))
           (if (SaigapCheck yi y1 y2)
             (if (SaigapCheck yi yp yn) (setq gyo T))
           ) 
         )           
      ))          
    ))
    ((= y1 y2) (cond
      ((= xp xn)
       (if (SaigapCheck y1 yp yn)
         (if (SaigapCheck xp x1 x2) (setq gyo T))
      ))
      ((= yp yn) (if (= y1 yp) (setq gyo T)))
      (T
       (if (SaigapCheck y1 yp yn)
         (progn
           (setq giulpn (/ (- yn yp) (float (- xn xp))))
           (setq sangpn (- yp (* giulpn xp)))
           (setq xi (/ (- y1 sangpn) (float giulpn)))
           (if (SaigapCheck xi x1 x2) 
             (if (SaigapCheck xi xp xn) (setq gyo T))
           )
         )
      ))     
    ))
    (T (progn
      (setq giul12 (/ (- y2 y1) (float (- x2 x1))))
      (setq sang12 (- y1 (* giul12 x1)))
      (cond
        ((= xp xn)
         (if (SaigapCheck xp x1 x2)
           (progn
             (setq yi (+ (* giul12 xp) sang12))
             (if (SaigapCheck yi yp yn)
               (if (SaigapCheck yi y1 y2) (setq gyo T))
             )
           )
        ))
        ((= yp yn)
         (if (SaigapCheck yp y1 y2)
           (progn
             (setq xi (/ (- yp sang12) (float giul12)))
             (if (SaigapCheck xi xp xn)
               (if (SaigapCheck xi x1 x2) (setq gyo T))
             )                
           )
        ))
        (T
         (progn
           (setq giulpn (/ (- yn yp) (float (- xn xp))))
           (setq sangpn (- yp (* giulpn xp)))
           (if (= giul12 giulpn) 
             (if (= sang12 sangpn) (setq gyo T))
             (progn
               (setq xi (/ (- sangpn sang12) (float (- giul12 giulpn))))
               (if (SaigapCheck xi xp xn)
                 (if (SaigapCheck xi x1 x2) (setq gyo T))
               )
             )
           ); if 종료
        ))
      ); cond 종료                         
    ))    
  )
  gyo
);함수07 defun 종료
;----------------------------------------------------- 
;   함수08. L2PlInterCheck 선분과 폴리라인의 교차여부 확인
(defun L2PlInterCheck (p1 p2 VLstM / gyo lstlen pp pn i)
  (setq lstlen (length VLstM))
  (setq gyo nil)
  (setq pn (car VLstM))
  (setq i 0)
  (while (and (< i (1- lstlen)) (not gyo))
    (setq i (1+ i))
    (setq pp pn)
    (setq pn (nth i VLstM))
    (if (L2LInterCheck p1 p2 pp pn) (setq gyo T))
  )
  gyo
);함수08 defun 종료
;----------------------------------------------------- 
;   함수09. ShortestPath4Vtx 정점에서 상대폴리라인에 닿는 최단경로 저장
(defun ShortestPath4Vtx (Vtx VLst VLstM / 
                         NVV Ndist PVV Pdist perp EndVtx)
  (setq NVV (GetNearestVtx Vtx VLst))
  (setq Ndist (car NVV))
  (setq perp nil)
  (setq PVV (GetPerpointVtx Vtx VLst))
  (setq Pdist (car PVV))
  (if (<= Ndist Pdist)
    (setq EndVtx (cadr NVV))
    (progn
      (setq EndVtx (cadr PVV))
      (setq perp T)
    )
  )
  (if (L2PlInterCheck Vtx EndVtx VLstM)
    (list T nil Vtx EndVtx)
    (list nil perp Vtx EndVtx)
  )
);함수09 defun 종료
;-----------------------------------------------------
;   함수10. VtxNumberCompare 시종점번호로 경로의 순서확인
(defun VtxNumberCompare (yosnum prvnum ingnum)
  (if (< (car yosnum) (car ingnum))
    (if (> (car yosnum) (car prvnum))
      T
      nil
    )
    (if (= (car yosnum) (car ingnum))
      (if (SaigapCheck (cadr yosnum) (cadr prvnum) (cadr ingnum))
        T
        nil
      )
      nil
    )
  )
);함수10 defun 종료
;-----------------------------------------------------
;   함수11. PonLCheck 선분상의 점인지 확인
(defun PonLCheck (Vtx p1 p2 / 
                  x0 y0 x1 y1 x2 y2 giulgi sangsu)
  (setq x0 (car Vtx))
  (setq y0 (cadr Vtx))
  (setq x1 (car p1))
  (setq y1 (cadr p1))
  (setq x2 (car p2))
  (setq y2 (cadr p2))
  (if (= x1 x2)
    (if (and (= x0 x1) (SaigapCheck y0 y1 y2)) T nil)
    (progn
      (setq giulgi (/ (- y2 y1) (float (- x2 x1))))
      (setq sangsu (- y1 (* giulgi x1)))
      (if (= y0 (+ (* giulgi x0) sangsu)) T nil)
    )
  )
);함수11 defun 종료
;-----------------------------------------------------
;   함수12. MidPtofPath 경로의 중점 좌표구하기
(defun MidPtofPath (path / xa1 ya1 xa2 ya2 xi yi)
  (setq xa1 (car (car path)))
  (setq ya1 (cadr (car path)))
  (setq xa2 (car (cadr path)))
  (setq ya2 (cadr (cadr path)))
  (setq xi (+ xa1 (/ (- xa2 xa1) (float 2))))
  (setq yi (+ ya1 (/ (- ya2 ya1) (float 2))))
  (list xi yi)
);함수12 defun 종료
;-----------------------------------------------------
;   함수13. GetPolyVtxDeruxe 폴리선상의 중점좌표를 포함시킴
(defun GetPolyVtxDeruxe (vlst / i vtx1 vtx2 midvtx drxlst)
  (setq drxlst nil)
  (setq vtx2 (car vlst))
  (setq drxlst (cons vtx2 drxlst))
  (setq i 0)
  (repeat (1- (length vlst))
    (setq i (1+ i))
    (setq vtx1 vtx2)
    (setq vtx2 (nth i vlst))
    (setq midvtx (MidPtofPath (list vtx1 vtx2)))
    (setq drxlst (cons midvtx drxlst))
    (setq drxlst (cons vtx2 drxlst))
  )
  (reverse drxlst)
);함수13 defun 종료

;-----------------------------------------------------
; 메인명령어설정
;-----------------------------------------------------
(defun c:CPL(/ *error* osm blm EntNm1 EntNm2 
             EntL1 EntL2 VLst1 VLst2 EntCl1 EntCl2
             i SPL1 SPL2 rSPL2 vtx path pVLst1 pVLst2
             prvpnt ingpnt yosnum ingnum prvnum 
             rrSPL2 intlst intpnt intPth
             ingPth prvPth flag Elev ipLst idcons CPLss)
  (princ "\n두 폴리선의 중심선 그리기 명령접수!")
  (setq osm (getvar "OSMODE"))
  (setq blm (getvar "BLIPMODE"))
  (command "undo" "be")
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar "OSMODE" osm)
    (setvar "BLIPMODE" blm)
    (if EntNm1 (redraw EntNm1 4))
    (if EntNm2 (redraw EntNm2 4))
    (command-s "undo" "e")
    (princ)
  ) 

  ; 과정01. 사용자로부터 폴리선 확보
  (setvar "OSMODE" 0)
  (setvar "BLIPMODE" 0)
  (setq EntNm1 (car (entsel "\n첫번째 폴리선 선택: ")))
  (if (null EntNm1)
    (progn
      (princ "폴리선 선택 실패!")
      (exit)
    )
  )
  (redraw EntNm1 3)
  (setq EntNm2 (car (entsel "\n두번째 폴리선 선택: ")))
  (if (null EntNm2)
    (progn
      (princ "폴리선 선택 실패!")
      (exit)
    )
  )
  (redraw EntNm2 3)
  (princ "\n과정01. 사용자로부터 폴리선 확보 완료") 

    ; 과정02. 두 폴리선의 2D정점리스트 확보
  (setq EntL1 (entget EntNm1))
  (setq EntL2 (entget EntNm2))
  (setq VLst1 (GetPolyVtx EntL1))
  (setq VLst2 (GetPolyVtx EntL2))
  ;(setq VLst1 (GetPolyVtxDeruxe VLst1))
  ;(setq VLst2 (GetPolyVtxDeruxe VLst2))  
  
  (if (Vlax-Curve-IsClosed EntNm1)
    (setq EntCl1 T)
    (setq EntCl1 nil)
  )
  (if (Vlax-Curve-IsClosed EntNm2) 
    (setq EntCl2 T)
    (setq EntCl2 nil)
  )
  (princ "\n과정02. 두 폴리선의 2D정점리스트 확보 완료") 

  ; 과정03. 각 정점에서 상대폴리선에 닿는 최단경로 리스트화
  (setq SPL1 nil)
  (setq SPL2 nil)

  (setq i 0)
  (setq pVLst1 nil)
  (setq pVLst2 nil)
  (repeat (length VLst1)
    (setq vtx (nth i VLst1))
    (setq i (1+ i))
    (setq path (ShortestPath4Vtx vtx VLst2 VLst1))
    (if (not (car path))
      (progn
        (if (cadr path)        
          (setq pVLst2 (cons (last path) pVLst2))
        )
        (setq SPL1 (cons (cddr path) SPL1))
      )
    )
  )
  (setq SPL1 (reverse SPL1))
  (setq i 0)
  (repeat (length VLst2)
    (setq vtx (nth i VLst2))
    (setq i (1+ i))
    (setq path (ShortestPath4Vtx Vtx VLst1 VLst2))
    (if (not (car path))
      (progn
        (if (cadr path)
          (setq pVLst1 (cons (last path) pVLst1))
        )
        (setq SPL2 (cons (cddr path) SPL2))
      )
    )
  )
  (setq SPL2 (reverse SPL2))
  (setq rSPL2 (mapcar 'reverse SPL2))
  (princ (strcat "\n첫번째 폴리선에서 그은 최단경로는 " (itoa (length SPL1)) "개, 두번째 폴리선에서 그은 최단경로는 " (itoa (length SPL2)) "개."))
  (princ "\n과정03. 각 정점에서 상대폴리선에 닿는 최단경로 리스트화 완료") 

  ; 과정04. 반대편에서 그은 수선의 발 정점리스트에 추가
  (foreach yoso pVLst2
    (setq flag nil)
    (setq i 0)
    (setq ingpnt (nth i VLst2))
    (while (and (< i (1- (length VLst2))) (not flag))
      (setq i (1+ i))
      (setq prvpnt ingpnt)
      (setq ingpnt (nth i VLst2))
      (if (PonLCheck yoso prvpnt ingpnt)
        (progn
          (setq VLst2 (ArrangeList VLst2 yoso T ingpnt))
          (setq flag T)
        )
      )
    )
    (if (and EntCl2 (not flag))
      (if (PonLCheck yoso (last VLst2) (car VLst2))
        (setq VLst2 (ArrangeList VLst2 yoso nil (last VLst2)))
      )
    )
  )
  (foreach yoso pVLst1
    (setq flag nil)
    (setq i 0)
    (setq ingpnt (nth i VLst1))
    (while (and (< i (1- (length VLst1))) (not flag))
      (setq i (1+ i))
      (setq prvpnt ingpnt)
      (setq ingpnt (nth i VLst1))
      (if (PonLCheck yoso prvpnt ingpnt)
        (progn
          (setq VLst1 (ArrangeList VLst1 yoso T ingpnt))
          (setq flag T)
        )
      )
    )
    (if (and EntCl1 (not flag))
      (if (PonLCheck yoso (last VLst1) (car VLst1))
        (setq VLst1 (ArrangeList VLst1 yoso nil (last VLst1)))
      )
    )
  )
  (princ "\n과정04. 반대편에서 그은 수선의 발 정점리스트에 추가 완료") 
  
  ; 과정05. 최단경로리스트의 적정위치에 역순리스트요소 병합
  (setq rrSPL2 nil)
  (foreach yoso rSPL2
    (setq yosnum (list (vl-position (car yoso) VLst1) 
                       (vl-position (cadr yoso) VLst2)
                 )
    )
    (setq ingPth (car SPL1))
    (setq ingnum (list (vl-position (car ingPth) VLst1) 
                       (vl-position (cadr ingPth) VLst2)
                 )
    )
    (setq flag nil)
    (if (>= (car yosnum) (car ingnum))
      (progn
        (setq i 0)
        (while (and (< i (- (length SPL1) 1)) (not flag))
          (setq i (1+ i))
          (setq prvPth ingPth)
          (setq prvnum ingnum)
          (setq ingPth (nth i SPL1))
          (setq ingnum (list (vl-position (car ingPth) VLst1) 
                             (vl-position (cadr ingPth) VLst2)
                       )
          )
          (if (VtxNumberCompare yosnum prvnum ingnum)
            (progn
              (setq SPL1 (ArrangeList SPL1 yoso T ingPth))
              (setq flag T)
            )
          )
        ); while 종료
      )
    ); if 종료
    (if (not flag)
      (setq rrSPL2 (cons yoso rrSPL2))
    )
  ); foreach 종료
  
  (setq rrSPL2 (reverse rrSPL2))
  (foreach yoso rrSPL2
    (setq intlst nil)
    (setq i 0)
    (setq ingpnt (MidPtofPath (nth i SPL1)))
    (repeat (- (length SPL1) 2)
      (setq i (1+ i))
      (setq prvpnt ingpnt)
      (setq ingpnt (MidPtofPath (nth i SPL1)))
      (if (L2LInterCheck (car yoso) (cadr yoso) prvpnt ingpnt)
        (setq intlst (cons (list (inters (car yoso) (cadr yoso) prvpnt ingpnt) (nth i SPL1)) intlst))
      )
    )
    (if intlst
      (if (> (length intlst) 1)
        (progn
          (setq intpnt (cadr (GetNearestVtx (car yoso) (mapcar 'car intlst))))
          (setq intPth (nth (vl-position intpnt (mapcar 'car intlst)) (mapcar 'cadr intlst)))
          (setq SPL1 (ArrangeList SPL1 yoso T intPth))
        )
        (setq SPL1 (ArrangeList SPL1 yoso T (cadr (car intlst))))
      )
    )
  )

  (princ (strcat "\n이제, 경로는 " (itoa (length SPL1)) "개"))
  (princ "\n과정05. 최단경로리스트의 적정위치에 역순리스트요소 병합 완료")

  ; 과정08. 구간 분할 수에 따른 새 폴리선 생성
  (setq ipLst nil)
  (setq idPL nil)
  (setq idcons nil)
  
  (setq ipLst (mapcar '(lambda (x) (MidPtofPath x)) SPL1))
  (setq EntCli EntCl1)

  (setq Elev (/ (- (cdr (assoc 38 EntL1)) (cdr (assoc 38 EntL2))) (float 2)))
  (setq idcons (vl-list* (cons 0 "LWPOLYLINE") 
                         (cons 100 "AcDbEntity")
                         (cons 100 "AcDbPolyline")
                         (cons 90 (length ipLst))
                         (cons 38 Elev)
                         (cons 70 0)
                         (mapcar '(lambda (x) (cons 10 x)) ipLst)
               )
  )
  (setq CPLss (ssadd))
  (entmake idcons)
  (ssadd (entlast) CPLss)
  (setq CPLss (cadr (sssetfirst nil CPLss)))
  
  (redraw EntNm1 4)
  (redraw EntNm2 4)
  (setvar "OSMODE" osm)
  (setvar "BLIPMODE" blm)
  (command "undo" "e")  
  (princ (strcat "\n따라단! 폴리라인 중심선그리기 완료"))
  (princ)
); defun 종료