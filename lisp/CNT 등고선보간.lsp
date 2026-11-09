;=====================================================
;  CNT 등고선보간
;  만든이 김호영 (@hogiyo95)

;  두 개의 등고선 사이에 그럴싸한 가짜등고선을 그려줍니다.
;  두 등고선 선택 후, 구간 분할 수를 입력하시면됩니다.
;  1999년, 故 장병진 선생님의 'intercon'을 기반으로 합니다.
;  기존의 등고선보간리습보다 정확도를 높였습니다.
;  또한, 시스템변수에도 영향을 끼치지 않습니다.
;  연산속도 향상을 위해 적정퀄리티에 맞췄습니다.
;  'CNT'를 입력하면 작동합니다.

;  제작: 2024.01.08
;=====================================================

; 작동과정 (명령창 "CNT" 입력)
    ; 과정01. 사용자로부터 등고선 확보
    ; 과정02. 사용자로부터 구간분할수 확보
    ; 과정03. 두 등고선의 2D정점리스트 확보
    ; 과정04. 각 정점에서 상대등고선에 닿는 최단경로 저장
    ;         1) 경로가 정점이 속한 등고선과 교차시 제외
    ;         2) 각각의 등고선에서 그은 시종점을 리스트화 
    ;         3) 시종점의 순서를 뒤집어 따로 저장
    ; 과정05. 최단경로들과 반대편역순리스트의 교차선제외
    ; 과정06. 최단경로리스트에 역순리스트요소 병합
    ; 과정07. 반복문 진입전 변수정리
    ; 과정08. 구간 분할 수에 따른 새 등고선 생성
    ;         1) 최단경로리스트에서 이을점확보
    ;         2) 등고선 생성
    ; 과정09. 명령이행 고지 및 하이라이트 제거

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
;   함수03. ArrangeList 리스트에 요소 끼워넣거나 제외하기
(defun ArrangeList (ListW target funcd listmem / pos i result ListB ListF)
  (setq pos (vl-position listmem ListW))
  (if pos
    (progn
      (if funcd
        (progn ;ADDBEFORE
          (setq i 0)
          (setq result nil)
          (repeat (length ListW)
            (if (= i pos)
              (setq result (cons target result))
            )
            (setq result (cons (nth i ListW) result))
            (setq i (1+ i))
          )
          (reverse result)     
        )
        (progn ;ADDAFTER
          (setq pos (1+ pos))
          (setq i 0)
          (setq result nil)
          (repeat (length ListW)
            (if (= i pos)
              (setq result (cons target result))
            )
            (setq result (cons (nth i ListW) result))
            (setq i (1+ i))
          )
          (reverse result)
        )
      )
    )
    ListW
  )
);함수03 defun 종료
;----------------------------------------------------- 
;   함수04. L2LInterCheck 선분과 선분의 교차여부 확인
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
    ((or (< (max x1 x2) (min xp xn))
         (> (min x1 x2) (max xp xn))
         (< (max y1 y2) (min yp yn))
         (> (min y1 y2) (max yp yn))
     )
     (setq gyo nil))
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
);함수04 defun 종료
;----------------------------------------------------- 
;   함수05. L2PlInterCheck 선분과 폴리라인의 교차여부 확인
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
);함수05 defun 종료
;----------------------------------------------------- 
;   함수06. ShortVtxPath4Vtx 정점에서 상대폴리라인에 닿는 최단경로 저장
(defun ShortVtxPath4Vtx (Vtx VLst VLstM / x0 y0 i sdist ingVtx distEx NrVtx)
  (setq sdist 1e308)
  (setq i 0)
  (setq x0 (car Vtx))
  (setq y0 (cadr Vtx))
  (repeat (length VLst)
    (setq ingVtx (nth i VLst))
    (setq i (1+ i))
    (setq distEx (+ (expt (- (car ingVtx) x0) 2) 
                    (expt (- (cadr ingVtx) y0) 2)
                 )
    )
    (if (< distEx sdist)
      (progn
        (setq sdist distEx)
        (setq NrVtx ingVtx)
      )
    )
  )
  (if (L2PlInterCheck Vtx NrVtx VLstM)
    (list T Vtx NrVtx)
    (list nil Vtx NrVtx)
  )
);함수06 defun 종료
;----------------------------------------------------- 
;   함수07. ExcludeInterPath 리스트상의 경로와 교차되는 요소 제거
(defun ExcludeInterPath (rSPL SPL / frSPL gyo i siyo jongyo iSPth isiP ijongP)
  (setq frSPL nil)
  (foreach yoso rSPL
    (setq siyo (car yoso))
    (setq jongyo (cadr yoso))
    (setq gyo nil)
    (setq i 0)
    (while (and (< i (1- (length SPL))) (not gyo))     
      (setq iSPth (nth i SPL))
      (setq i (1+ i))
      (setq isiP (car iSPth))
      (setq ijongP (cadr iSPth))
      (if (L2LInterCheck isiP ijongP siyo jongyo)
        (setq gyo T)
      )
    ); while 종료
    (if (not gyo)
      (setq frSPL (cons yoso frSPL))
    )
  ); foreach 종료
  (reverse frSPL)
);함수07 defun 종료
;-----------------------------------------------------
;   함수08. VtxNumberCompare 시종점번호로 경로의 순서확인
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
);함수08 defun 종료
;-----------------------------------------------------
;   함수09. GetidPt 최단경로의 n분점 좌표구하기
(defun GetidPt (path i dv / xa1 ya1 xa2 ya2 xi yi)
  (setq xa1 (car (car path)))
  (setq ya1 (cadr (car path)))
  (setq xa2 (car (cadr path)))
  (setq ya2 (cadr (cadr path)))
  (setq xi (+ xa1 (* i (/ (- xa2 xa1) (float dv)))))
  (setq yi (+ ya1 (* i (/ (- ya2 ya1) (float dv)))))
  (list xi yi)
);함수09 defun 종료
;-----------------------------------------------------
;   함수10. BeSuitPnt
(defun BeSuitPnt (pnt1 pnt2 tol)
  (< (sqrt (+ (expt (- (car pnt2) (car pnt1)) 2) 
              (expt (- (cadr pnt2) (cadr pnt1)) 2)
           )
     ) 
     tol
  )
);함수10 defun 종료

;-----------------------------------------------------
; 메인명령어설정
;-----------------------------------------------------
(defun c:CNT(/ *error* osm blm lpr tol EntNm1 EntNm2 OldNum 
             EntL1 EntL2 VLst1 VLst2 EntCl1 EntCl2 CNTss
             i SPL1 SPL2 rSPL1 rSPL2 vtx path 
             yosnum ingnum prvnum ingPth prvPth flag 
             Elev1 Elev2 dvElev ipLst idcons zi)
  (princ "\n등고선 보간 명령접수!")
  (setq osm (getvar "OSMODE"))
  (setq blm (getvar "BLIPMODE"))
  (setq lpr (getvar "LUPREC"))
  (setq tol (/ (float 1) (expt 10 lpr)))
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

  ; 과정01. 사용자로부터 등고선 확보
  (setvar "OSMODE" 0)
  (setvar "BLIPMODE" 0)
  (setq CNTss (ssadd))
  (setq EntNm1 (car (entsel "\n첫번째 등고선 선택: ")))
  (if (null EntNm1)
    (progn
      (princ "등고선 선택 실패!")
      (exit)
    )
  )
  (redraw EntNm1 3)
  (setq EntNm2 (car (entsel "\n두번째 등고선 선택: ")))
  (if (null EntNm2)
    (progn
      (princ "등고선 선택 실패!")
      (exit)
    )
  )
  (redraw EntNm2 3)
  (princ "\n과정01. 사용자로부터 등고선 확보 완료") 
  
  ; 과정02. 사용자로부터 구간분할수 확보  
  (if DevNum
    (setq OldNum DevNum)
    (setq OldNum 5)
  )
  (setq DevNum (getint (strcat "\n구간 분할 수<"(itoa OldNum)">: ")))
  (if (null DevNum) (setq DevNum OldNum))
  (if (< DevNum 2)
    (progn
      (alert "2개의 구간 이상으로 분할되어야 합니다.")
      (exit)
    )
  )
  (princ "\n과정02. 사용자로부터 구간분할수 확보 완료") 

    ; 과정03. 두 등고선의 2D정점리스트 확보
  (setq EntL1 (entget EntNm1))
  (setq EntL2 (entget EntNm2))
  (setq VLst1 (GetPolyVtx EntL1))
  (setq VLst2 (GetPolyVtx EntL2))
  (setq EntCl1 nil)
  (setq EntCl2 nil)
  (if (Vlax-Curve-IsClosed EntNm1)
    (setq EntCl1 T)
    (if (BeSuitPnt (car VLst1) (last VLst1) tol)
      (progn 
        ;(setq VLst1 (cdr VLst1))
        (setq EntCl1 T)
      )
    )
  )
  (if (Vlax-Curve-IsClosed EntNm2) 
    (setq EntCl2 T)
    (if (BeSuitPnt (car VLst2) (last VLst2) tol)
      (progn 
        ;(setq VLst2 (cdr VLst2))
        (setq EntCl2 T)
      )
    )
  )
  
  (princ "\n과정03. 두 등고선의 2D정점리스트 확보 완료") 

  ; 과정04. 각 정점에서 상대등고선에 닿는 최단경로 리스트화
  (setq SPL1 nil)
  (setq SPL2 nil)

  (setq i 0)
  (repeat (length VLst1)
    (setq vtx (nth i VLst1))
    (setq i (1+ i))
    (setq path (ShortVtxPath4Vtx Vtx VLst2 VLst1))
    (if (not (car path))
      (progn
        (setq path (cdr path))
        (setq SPL1 (cons path SPL1))
      )
    )
  )
  (setq SPL1 (reverse SPL1))
  (setq i 0)
  (repeat (length VLst2)
    (setq vtx (nth i VLst2))
    (setq i (1+ i))
    (setq path (ShortVtxPath4Vtx Vtx VLst1 VLst2))
    (if (not (car path))
      (progn
        (setq path (cdr path))
        (setq SPL2 (cons path SPL2))
      )
    )
  )
  (setq SPL2 (reverse SPL2))
  (setq rSPL1 (mapcar 'reverse SPL1))
  (setq rSPL2 (mapcar 'reverse SPL2))
  (princ (strcat "\n첫번째 등고선에서 그은 최단경로는 " (itoa (length SPL1)) "개, 두번째 등고선에서 그은 최단경로는 " (itoa (length SPL2)) "개."))
  (princ "\n과정04. 각 정점에서 상대등고선에 닿는 최단경로 리스트화 완료") 
  
  ; 과정05. 최단경로들과 반대편역순리스트의 교차선제외
  (setq rSPL2 (ExcludeInterPath rSPL2 SPL1))
  (setq rSPL1 (ExcludeInterPath rSPL1 SPL2))
  (princ (strcat "\n첫번째 경로에 추가될 요소는 " (itoa (length rSPL2)) "개, 두번째 경로에 추가될 요소는 " (itoa (length rSPL1)) "개."))
  (princ "\n과정05. 최단경로들과 반대편역순리스트의 교차선제외 완료") 
  
  ; 과정06. 최단경로리스트의 적정위치에 역순리스트요소 병합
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
    (if (< (car yosnum) (car ingnum))
      (setq SPL1 (cons yoso SPL1))
      (progn
        (setq i 0)
        (setq flag nil)
        (while (and (< i (- (length SPL1) 2)) (not flag))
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
  ); foreach 종료
  (foreach yoso rSPL1
    (setq yosnum (list (vl-position (car yoso) VLst2) 
                       (vl-position (cadr yoso) VLst1)
                 )
    )
    (setq ingPth (car SPL2))
    (setq ingnum (list (vl-position (car ingPth) VLst2) 
                       (vl-position (cadr ingPth) VLst1)
                 )
    )
    (if (< (car yosnum) (car ingnum))
      (setq SPL2 (cons yoso SPL2))
      (progn
        (setq i 0)
        (setq flag nil)
        (while (and (< i (- (length SPL2) 2)) (not flag))
          (setq i (1+ i))
          (setq prvPth ingPth)
          (setq prvnum ingnum)
          (setq ingPth (nth i SPL2))
          (setq ingnum (list (vl-position (car ingPth) VLst2) 
                             (vl-position (cadr ingPth) VLst1)
                       )
          )
          (if (VtxNumberCompare yosnum prvnum ingnum)
            (progn
              (setq SPL2 (ArrangeList SPL2 yoso T ingPth))
              (setq flag T)
            )
          )
        ); while 종료
      )
    ); if 종료
  ); foreach 종료
  (princ (strcat "\n이제, 첫번째 경로는 " (itoa (length SPL1)) "개, 두번째 경로는 " (itoa (length SPL2)) "개."))
  (princ "\n과정06. 최단경로리스트의 적정위치에 역순리스트요소 병합 완료")
  
  ; 과정07. 반복문 진입전 변수정리
  (setq SPL2 (mapcar 'reverse SPL2))
  (setq Elev1 (cdr (assoc 38 EntL1)))
  (setq Elev2 (cdr (assoc 38 EntL2)))
  (setq dvElev (/ (- Elev2 Elev1) (float DevNum)))
  (princ "\n과정07. 반복문 진입전 변수정리 완료")
  
  ; 과정08. 구간 분할 수에 따른 새 등고선 생성
  (setq i 0)
  (repeat (1- DevNum)
    (setq i (1+ i))
    (setq ipLst nil)
    (setq EntCli nil)
    (setq idPL nil)
    (setq idcons nil)
    (setq zi nil)
    ;       1) 최단경로리스트에서 이을점확보
    (cond
      ((< (* i 2) DevNum) 
       (progn
         (setq ipLst (mapcar '(lambda (x) (GetidPt x i DevNum)) SPL1))
         (setq EntCli EntCl1)
       ))
      ((= (* i 2) DevNum)
       (if (> (length SPL1) (length SPL2))
         (progn
           (setq ipLst (mapcar '(lambda (x) (GetidPt x i DevNum)) SPL1))
           (setq EntCli EntCl1)
         )
         (progn
           (setq ipLst (mapcar '(lambda (x) (GetidPt x i DevNum)) SPL2))
           (setq EntCli EntCl2)
         )
       ))
      ((> (* i 2) DevNum) 
       (progn
        (setq ipLst (mapcar '(lambda (x) (GetidPt x i DevNum)) SPL2))
        (setq EntCli EntCl2)
       ))
    )

    ;       2) 등고선 생성
    (setq zi (+ Elev1 (* i dvElev)))
    (if EntCli
      (setq idcons (vl-list* (cons 0 "LWPOLYLINE") 
                             (cons 100 "AcDbEntity")
                             (cons 100 "AcDbPolyline")
                             (cons 90 (length ipLst))
                             (cons 38 zi)
                             (cons 70 1)
                             (mapcar '(lambda (x) (cons 10 x)) ipLst)
                   )
      )
      (setq idcons (vl-list* (cons 0 "LWPOLYLINE") 
                             (cons 100 "AcDbEntity")
                             (cons 100 "AcDbPolyline")
                             (cons 90 (length ipLst))
                             (cons 38 zi)
                             (cons 70 0)
                             (mapcar '(lambda (x) (cons 10 x)) ipLst)
                   )
      )
    )

    ;(if EntCli
    ;  (setq idcons (cons (cons 70 1) idcons))
    ;  (setq idcons (cons (cons 70 0) idcons))
    ;  ;(setq idcons 
    ;  ;  (append idcons (list (cons 70 0)))
    ;  ;)
    ;)
    (entmake idcons)
    (ssadd (entlast) CNTss)
    (princ (strcat "\n과정08. " (itoa i) "/" (itoa DevNum) "지점의 가짜등고선 생성완료"))
  )

  ; 과정09. 명령이행 고지 및 하이라이트 제거
  (setq CNTss (cadr (sssetfirst nil CNTss)))
  (redraw EntNm1 4)
  (redraw EntNm2 4)
  (setvar "OSMODE" osm)
  (setvar "BLIPMODE" blm)
  (command "undo" "e")  
  (princ (strcat "\n따라단! 등고선 " (itoa DevNum) "분할 보간완료"))
  (princ)
); defun 종료

