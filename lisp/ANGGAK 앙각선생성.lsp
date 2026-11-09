;=====================================================
;  ANGGAK 앙각선생성
;  만든이 김호영 (@hogiyo95)

;  일조 및 채광사선, 문화재앙각 등의 확인에 사용가능합니다.
;  입력한 고도에 해당하는 앙각선을 생성합니다.
;  Z값을 갖는 3D폴리선을 선택해줍니다.
;  일반폴리선일 경우 평지로 가정합니다.

;  폴리선이 열린 경우, 앙각사선을 생성합니다.
;  정북일조사선 및 채광사선 등을 확인할 수 있습니다.
;  앙각의 시작높이, 각도, 앙각의 방향을 설정합니다.

;  폴리선이 닫힌 경우, 방사형앙각선을 생성합니다.
;  문화재앙각 등 방사형으로 확장된 앙각을 확인가능합니다.
;  앙각의 시작높이, 각도를 설정합니다.

;  제작: 2024.03.23
;=====================================================

; 작동과정 (명령창 "ANGGAK" 입력)
    ; 과정01. 사용자로부터 앙각기준선 확보
    ; 과정02. 사용자로부터 앙각조건 확보
    ;         1) 앙각의 시작높이 확보
    ;         2) 앙각(높이/이격거리)확보
    ;         3) 고도표현 텍스트높이 확보
    ;         4) 앙각의 방향 확보
    ; 과정03. 앙각선을 확인할 고도 확보
    ; 과정04. 앙각조건에 따른 앙각선 생성루프진입
    ;           CASE1) 특정방향 앙각사선
    ;           1) 앙각정점리스트에서 이을점확보
    ;           2) 기준선보다 뒤에있는 선분정리
    ;           3) 앙각선 생성
    ;           4) 고도확인용 텍스트생성
    ;           5) 추가확인고도 확보(미확보시 종료)
    ;           CASE2) 방사형앙각선
    ;           1) 각 정점에서 시계,반시계방향 앙각점획득
    ;           2) 벌지값 산입
    ;           3) 앙각정점리스트 병합 및 제외
    ;           4) 앙각선 생성
    ;           5) 고도확인용 텍스트생성
    ;           6) 추가확인고도 확보(미확보시 종료)
    ; 과정05. 명령이행 고지 및 하이라이트 제거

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
;   함수02. P2Pdist 점과점사이의거리 구하기
(defun P2Pdist (x0 y0 xp yp)
  (sqrt (+ (expt (- xp x0) 2) (expt (- yp y0) 2)))
);함수02 defun 종료
;-----------------------------------------------------
;   함수03. GetPolyVtx3D 앙각기준선의 3D정점리스트 획득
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
);함수03 defun 종료
;-----------------------------------------------------
;   함수04. GetAnggakPoint 앙각사선에 따른 해당고도 앙각점획득
(defun GetAnggakPoint (Vtx hght tanalpha angVec evchk / xv yv)
  (if (= tanalpha 0)
    (progn (princ "\n앙각이 지표면과 평행합니다") (exit))
    (setq vecSc (/ (float (- evchk (+ hght (caddr Vtx))))
                  (* (sqrt (+ (expt (car angVec) 2) (expt (cadr angVec) 2))) tanalpha)
                )
    )
  )
  (setq xv (+ (car Vtx) (* (car angVec) vecSc)))
  (setq yv (+ (cadr Vtx) (* (cadr angVec) vecSc)))
  (if (< vecSc 0) 
    (list xv yv nil)
    (if (zerop vecSc) 
      (list xv yv 0) 
      (list xv yv 1)
    )
  )
);함수04 defun 종료
;-----------------------------------------------------
;   함수05. GetAnggakRadious 앙각사선에 따른 해당고도 앙각원의 반지름획득
(defun GetAnggakRadious (Vtx hght tanalpha evchk / xv yv angRad)
  (if (= tanalpha 0)
    (progn (princ "\n앙각이 지표면과 평행합니다") (exit))
    (setq angRad (/ (- evchk (+ hght (caddr Vtx))) (float tanalpha)))
  )
);함수05 defun 종료
;-----------------------------------------------------
;   함수06. GetPerPntfromPLR 한 정점에서 선분에 수직되고 반지름값만큼 떨어진 점 획득
(defun GetPerPntfromPLR (pnt line Rad / p1 p2 Vec VecSc ppCCW ppCW)
  (setq p1 (car Line))
  (setq p2 (cadr Line))
  (setq Vec (list (- (car p2) (car p1)) (- (cadr p2) (cadr p1))))
  (setq VecSc (/ (float Rad) (P2Pdist (car p1) (cadr p1) (car p2) (cadr p2))))
  (setq ppCCW (list (- (car pnt) (* VecSc (cadr Vec))) (+ (cadr pnt) (* VecSc (car Vec)))))
  (setq ppCW (list (+ (car pnt) (* VecSc (cadr Vec))) (- (cadr pnt) (* VecSc (car Vec)))))
  (list ppCCW ppCW)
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
           (setq giulpn (/ (- yn yp) (- xn xp)))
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
           (setq giulpn (/ (- yn yp) (- xn xp)))
           (setq sangpn (- yp (* giulpn xp)))
           (setq xi (/ (- y1 sangpn) giulpn))
           (if (SaigapCheck xi x1 x2) 
             (if (SaigapCheck xi xp xn) (setq gyo T))
           )
         )
      ))     
    ))
    (T (progn
      (setq giul12 (/ (- y2 y1) (- x2 x1)))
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
             (setq xi (/ (- yp sang12) giul12))
             (if (SaigapCheck xi xp xn)
               (if (SaigapCheck xi x1 x2) (setq gyo T))
             )                
           )
        ))
        (T
         (progn
           (setq giulpn (/ (- yn yp) (- xn xp)))
           (setq sangpn (- yp (* giulpn xp)))
           (if (= giul12 giulpn) 
             (if (= sang12 sangpn) (setq gyo T))
             (progn
               (setq xi (/ (- sangpn sang12) (- giul12 giulpn)))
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
;   함수08. GetBulgefromLLR 두 선분과 반지름값을 통해 벌지값또는 교차점획득
(defun GetBulgefromLLR (Line1 Line2 Rad wise / 
                        p1 p2 dist prpd bulge)
  (setq p1 (cadr Line1))
  (setq p2 (car Line2))
  (setq dist (P2Pdist (car p1) (cadr p1) (car p2) (cadr p2)))
  (setq prpd (sqrt (- (expt Rad 2) (expt (/ (float dist) 2) 2))))
  ;(princ prpd)
  (setq bulge (sqrt (/ (float (- Rad prpd))
                      (+ Rad prpd)
                    )
              )
  )
  (if (L2LInterCheck (car Line1) p1 p2 (cadr Line2))
    (inters (car Line1) p1 p2 (cadr Line2) T)
    (if wise
      (- bulge) bulge
    ); T는 반시계, nil은 시계
  )
);함수08 defun 종료
;-----------------------------------------------------
;   함수09. ClosedPLWise 닫힌 폴리라인의 방향확인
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
  (if (>= cal 0) (princ "\n  <<반시계방향>>\n") (princ "\n  <<시계방향>>\n"))
  (if (>= cal 0) T nil);반시계T, 시계nil
);함수09 defun 종료
;-----------------------------------------------------
;   함수10. lib:IsPtInView 주어진 점이 현재 화면에 보이는지 판단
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
);함수10 defun 종료
;-----------------------------------------------------
;   함수11. lib:pt_extents 최소최대 XYZ 좌표를 계산하여 객체의 경계정의
;   http://www.theswamp.org/index.php?topic=15123.0
(defun  lib:pt_extents (vlist / tmp)
  (setq tmp (mapcar '(lambda (x) (vl-remove-if 'null x))
                      (mapcar '(lambda (what) 
                                 (mapcar '(lambda (x) (nth what x)) vlist)
                               ) '(0 1 2)
                      )
            )
  )
  (list (mapcar '(lambda(x)(apply 'min x)) tmp)(mapcar '(lambda(x)(apply 'max x)) tmp))
);함수11 defun 종료
;-----------------------------------------------------
;   함수12. lib:Zoom2Lst 주어진 점 리스트를 포함하는 영역으로 화면을 줌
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
);함수12 defun 종료
;-----------------------------------------------------
;   함수13. GetOutlineOfObj 닫힌 폴리라인의 외곽선만 따기
;   (External contour of objects 변용)
(defun GetOutlineOfObj (obj / *error* osm adoc blks inspt csp unnamed_block
                       tmp_blk MinPt MaxPt DS sset hiden pt pl sc ec ret
                       hiden pt pl lays lay loc zch zpt zh)
  
  ; 에러대응함수 설정
  (defun *error* (msg)
    (princ msg)
    (mapcar '(lambda (x) (vla-put-Visible x :vlax-true)) hiden)
    (if (and tmp_blk (not (vlax-erased-p tmp_blk))(vlax-write-enabled-p tmp_blk))
      (vla-Erase tmp_blk))
    (if osm (setvar "OSMODE" osm))
    (if zch (command-s "_.ZOOM" "C" zpt zh))
    (foreach x loc (vla-put-lock x :vlax-true))
  )

  ; 초기 설정
  (vl-load-com)
  (setq zch nil)
  (setq osm (getvar "OSMODE"))
  (if (zerop (getvar "WORLDUCS"))
    (progn
      (vl-cmdf "_.UCS" "")
      (vl-cmdf "_.Plan" "")
    )
  )
  (setq adoc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (setq blks (vla-get-blocks adoc))
  (setq lays (vla-get-layers adoc))
  (vlax-for lay lays
    (if (= (vla-get-lock lay) :vlax-true)
      (progn 
        (vla-put-lock lay :vlax-false) 
        (setq loc (cons lay loc))
      )
    )
  )
  (setq inspt '(0 0 0))
  (setq obj (list (vlax-ename->vla-object obj)))
  (setq csp (vla-objectidtoobject adoc (vla-get-ownerid (car obj))))
  (setq unnamed_block (vla-add (vla-get-blocks adoc)(vlax-3d-point inspt) "*U"))
  (setq lay (vla-item lays (getvar "CLAYER")))
  (if (= (vla-get-lock lay) :vlax-true)
    (progn 
      (vla-put-lock lay :vlax-false) 
      (setq loc (cons lay loc))
    )
  )
  (vla-copyobjects (vla-get-activedocument (vlax-get-acad-object))
                   (vlax-make-variant (vlax-safearray-fill 
                                        (vlax-make-safearray vlax-vbobject (cons 0 (1- (length obj))))
                                        obj
                                      )
                   ) 
                   unnamed_block
  )
  (setq tmp_blk (vla-insertblock csp (vlax-3d-point inspt) (vla-get-name unnamed_block) 1.0 1.0 1.0 0.0))
  (vla-GetBoundingBox tmp_blk 'MinPt 'MaxPt)
  (setq MinPt (vlax-safearray->list MinPt)
        MaxPt (vlax-safearray->list MaxPt)
        DS (max (distance MinPt (list (car MinPt)(cadr MaxPt)))
                (distance MinPt (list (car MaxPt)(cadr MinPt)))
           )
        DS (* 0.2 DS) ;1/5
        DS (max DS 10) 
        MinPt (mapcar '- MinPt (list DS DS))
        MaxPt (mapcar '+ MaxPt (list DS DS))
  )
  (setq zpt (getvar "VIEWCTR"))
  (setq zh (getvar "VIEWSIZE"))
  (setq zch (lib:Zoom2Lst (list MinPt MaxPt)))
  (setq sset (ssget "_C" MinPt MaxPt))
  (if sset 
    (progn 
      (setvar "OSMODE" 0)
      (setq hiden (mapcar 'vlax-ename->vla-object (vl-remove-if 'listp (mapcar 'cadr (ssnamex sset))))
            hiden (vl-remove tmp_blk hiden))
      (mapcar '(lambda(x)(vla-put-Visible x :vlax-false)) hiden)
      (setq pt (mapcar '+ MinPt (list (* 0.5 DS)(* 0.5 DS))))
      (vl-cmdf "_.RECTANG" (trans MinPt 0 1) (trans MaxPt 0 1))
      (setq pl (vlax-ename->vla-object (entlast)))
      (setq sc (1- (vla-get-count csp)))
      (if (VL-CATCH-ALL-ERROR-P (VL-CATCH-ALL-APPLY 
                                  '(lambda () (vl-cmdf "_-BOUNDARY" (trans pt 0 1) "")
                                              (while (> (getvar "CMDACTIVE") 0) (command ""))
                                   )
                                )
          )
          (princ "\n외곽선따기 실패!")
      )
      (setq ec (vla-get-count csp))
      (while (< sc ec)
        (setq ret (append ret (list (vla-item csp sc))) 
              sc (1+ sc)
        )
      )
      (setq ret (vl-remove pl ret))
      (mapcar '(lambda (x)(vla-Erase x)(vlax-release-object x))
               (list pl tmp_blk)
      )
      (setq pl nil 
            tmp_blk nil
      )
      (setq ret (mapcar '(lambda ( x / mipt) (vla-GetBoundingBox x 'MiPt nil)
                                (setq MiPt (vlax-safearray->list MiPt))
                                (list MiPt x))
                         ret
                )
      )
      (setq ret (vl-sort ret '(lambda (e1 e2)(< (distance MinPt (car e1))(distance MinPt (car e2))))))
      (setq pl (nth 1 ret) ret (vl-remove pl ret)) 
      (mapcar 'vla-erase (mapcar 'cadr ret))
      (mapcar '(lambda(x)(vla-put-Visible x :vlax-true)) hiden)
      (foreach x loc (vla-put-lock x :vlax-true))
      (if pl 
        (mapcar '(lambda (x) (if (vlax-write-enabled-p x)(vla-Erase x))) obj)
        (princ "\n외곽선따기 실패!")
      )
    )
  )
  (VL-CATCH-ALL-APPLY '(lambda ()(mapcar 'vlax-release-object
                                        (list unnamed_block tmp_blk csp blks lays)
                                 )
                       )
  )
  (setvar "OSMODE" osm)
  (vlax-release-object adoc)
  (if zch (command "_.ZOOM" "C" zpt zh))
  (princ)
);함수13 defun 종료

;-----------------------------------------------------
; 메인명령어설정
;-----------------------------------------------------
(defun c:ANGGAK(/ cmd *error* entNm VtxLst EntCl ANGGAKss hght tanalpha revp
                txth angp1 angp2 angVec kind VtxLst0 evchk apLst i 
                apcLst p1 p2 p1dat p2dat intp apcons yoscon ang1
                rad1 rad2 perplst1 perplst2 CCWdat1 CCWdat2 CCWdat3 CCWdat4 
                CCWp2 CCWblg prvyos2 nowdat newdat)

  (princ "\n앙각선 생성 명령접수!")
  (setq cmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (command "undo" "be")
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setq ANGGAKss (cadr (sssetfirst nil ANGGAKss)))
    (if entNm (redraw entNm 4))
    (setvar "CMDECHO" 0)
    (command-s "undo" "e")
    (setvar "CMDECHO" cmd)
    (princ)
  ) 

  ; 과정01. 사용자로부터 앙각기준선 확보
  (setq ANGGAKss (ssadd))
  (setq entNm (car (entsel "\n앙각기준선 선택: ")))
  (if (null entNm)
    (progn
      (princ "앙각기준선 선택 실패!")
      (exit)
    )
  )
  (redraw entNm 3)
  
  (setq VtxLst (GetPolyVtx3D entNm))
  (setq EntCl nil)
  (if (Vlax-Curve-IsClosed entNm)
    (progn
      (setq EntCl T)
      (if (/= (car VtxLst) (last VtxLst))
        (setq VtxLst (append VtxLst (list (car VtxLst))))
      )
      (alert "\n닫힌도형인 관계로,\n방사형으로 확장된 앙각선을 생성합니다!")
    )
    (alert "\n열린도형인 관계로,\n방향을 갖는 앙각사선을 생성합니다!")
  )
  (princ "\n과정01. 앙각기준선의 3D정점리스트 확보 완료") 
  
  ; 과정02. 사용자로부터 앙각조건 확보
  
  ;       1) 앙각의 시작높이 확보
  (if AGhght
    (setq hght AGhght)
    (setq hght 0.0)
  )
  (setq AGhght (getreal (strcat "\n앙각의 시작높이<" (rtos hght 2 2) ">: ")))
  (if (not AGhght) (setq AGhght hght))
  
  ;       2) 앙각 확보
  (if (not AGanggak) (setq AGanggak 0.5))
  (setq tanalpha (getreal (strcat "\n앙각입력(높이/이격거리) <" (rtos AGanggak 2 2) ">: ")))
  (if (not tanalpha) (setq tanalpha AGanggak))
  (setq AGanggak tanalpha)
  (setq revp nil)
  (if (< tanalpha 0) 
    (progn 
      (setq tanalpha (- tanalpha))
      (setq revp T)
    )
  )

  (if (not AGtxth) (setq AGtxth 1000))
  (setq txth (getreal (strcat "\n텍스트높이 <" (rtos AGtxth 2 2) ">: ")))
  (if (not txth) (setq txth AGtxth) (setq AGtxth txth))

  ;       2) 앙각의 방향 확보
  (if EntCl
    (progn
      (if (ClosedPLWise VtxLst)
        (setq VtxLst (reverse VtxLst))
      )
      (setq kind "방사형앙각선")
    )
    (progn
      (setq angp1 nil)
      (while (not angp1)
        (setq angp1 (getpoint "\n앙각사선의 방향"))
      )
      (setq angp2 nil)
      (while (not angp2) 
        (setq angp2 (getpoint angp1 "\n앙각사선의 방향"))
        (if (eq angp1 angp2) (setq angp2 nil))
      )
      (setq angVec (list (- (car angp2) (car angp1)) (- (cadr angp2) (cadr angp1)) 0))
      (setq VtxLst0 (mapcar '(lambda (x) (list (car x) (cadr x))) VtxLst))
      (setq kind "앙각사선")
    )
  )

  (princ (strcat "\n" kind "의 시작높이는 " (rtos AGhght 2 2) ", 각도는 " (rtos tanalpha 2 2)))
  (princ "\n과정02. 사용자로부터 앙각조건 확보 완료")

  ; 과정03. 앙각선을 확인할 첫번째 고도 확보
  (setq evchk nil)
  (while (not evchk) (setq evchk (getreal "\n앙각선을 확인할 고도 <>: ")))  
  (princ "\n과정03. 앙각선을 확인할 첫번째 고도 확보")
  
  ; 과정04. 앙각조건에 따른 앙각선 생성루프진입
  (if angp1
    ; CASE1) 특정방향 앙각사선
    (while evchk
      ; 1) 앙각정점리스트에서 이을점확보
      (setq apLst (mapcar '(lambda(x) (GetAnggakPoint x AGhght tanalpha angVec evchk)) VtxLst))
      
      ; 2) 기준선보다 뒤에있는 선분정리
      (setq apcLst nil)
      (setq p2 (car apLst))
      (setq p2dat (last p2))
      (setq p2 (list (car p2) (cadr p2)))
      (if (not p2dat)
        (setq apcLst (cons (car VtxLst0) apcLst))
        (setq apcLst (cons p2 apcLst))
      )
      (setq i 0)
      (repeat (1- (length apLst))
        (setq i (1+ i))
        (setq p1 p2)
        (setq p1dat p2dat)
        (setq p2 (nth i apLst))
        (setq p2dat (last p2))
        (setq p2 (list (car p2) (cadr p2)))
        (cond 
          ((not p1dat) 
           (cond
             ((not p2dat) (setq apcLst (cons (nth i VtxLst0) apcLst)))
             ((zerop p2dat) (setq apcLst (cons p2 apcLst)))
             (T 
               (progn
                 (setq intp (inters p1 p2 (nth (1- i) VtxLst0) (nth i VtxLst0) T))
                 (if intp (setq apcLst (cons intp apcLst)))
                 (setq apcLst (cons p2 apcLst))
               ))
           ))
          ((zerop p1dat) 
           (if (not p2dat)
             (setq apcLst (cons (nth i VtxLst0) apcLst))
             (setq apcLst (cons p2 apcLst))
           ))
          (T 
           (if (not p2dat)
             (progn
               (setq intp (inters p1 p2 (nth (1- i) VtxLst0) (nth i VtxLst0) T))
               (if intp (setq apcLst (cons intp apcLst)))
               (setq apcLst (cons (nth i VtxLst0) apcLst))
             )
             (setq apcLst (cons p2 apcLst))
           ))
        )
      )
      (setq apLst (reverse apcLst))
      
      ; 3) 앙각선 생성     
      (setq apcons (list 
                     (cons 0 "LWPOLYLINE")
                     (cons 100 "AcDbEntity")
                     (cons 100 "AcDbPolyline")
                     (cons 90 (length apLst))
                     (cons 38 0)
                   )
      )
      (foreach yoso apLst
        (setq yoscon (cons 10 yoso))
        (setq apcons (append apcons (list yoscon)))
      )
      (if EntCl
        (setq apcons 
          (append apcons (list (cons 70 1)))
        )
        (setq apcons 
          (append apcons (list (cons 70 0)))
        )
      )
      (entmake apcons)
      (ssadd (entlast) ANGGAKss)
      
      ; 4) 고도확인용 텍스트생성
      (setq ang1 (angle (car apLst) (cadr apLst)))
      (if (> ang1 pi) (setq ang1 (- ang1 (* 2 pi))))
      (entmake (list 
                 (cons 0 "TEXT")
                 (cons 100 "AcDbEntity")
                 (cons 100 "AcDbText")
                 (cons 1 (rtos evchk 2 2))
                 (cons 7 "STANDARD")
                 (cons 10 (car apLst))
                 (cons 11 (car apLst))
                 (cons 40 txth)
                 (cons 50 ang1)
                 (cons 72 0)
                 (cons 73 0)
               )
      )
      (ssadd (entlast) ANGGAKss)
      ; 5) 추가확인고도 확보(미확보시 종료)
      (princ (strcat "\n과정04. 고도" (rtos evchk 2 2) "지점의 앙각선 생성완료"))
      (setq evchk (getreal "\n앙각선을 확인할 고도 <>: "))
    )

    ; CASE2) 방사형앙각선
    (while evchk
      ; 1) 각 정점에서 반시계방향 수직앙각점획득
      (setq apLst nil)
      (setq i 0)
      (setq p2 (car VtxLst))
      (setq rad2 (GetAnggakRadious p2 hght tanalpha evchk))
      (repeat (1- (length VtxLst))
        (setq i (1+ i))
        (setq p1 p2)
        (setq rad1 rad2)
        (setq p2 (nth i VtxLst))
        (setq rad2 (GetAnggakRadious p2 hght tanalpha evchk))
        (setq perplst1 (GetPerPntfromPLR p1 (list p1 p2) rad1))
        (setq perplst2 (GetPerPntfromPLR p2 (list p1 p2) rad2))
        (setq apLst (cons (list (car perplst1) 0) apLst))
        (setq apLst (cons (list (car perplst2) rad2) apLst))
      )
      (setq apLst (reverse apLst))

      ; 2) 벌지값 산입
      (setq CCWdat3 (car apLst))
      (setq CCWdat4 (cadr apLst))
      (setq i 1)
      (repeat (1- (/ (length apLst) 2))
        (setq i (+ i 2))
        (setq CCWdat1 CCWdat3)
        (setq CCWdat2 CCWdat4)
        (setq CCWp2 (car CCWdat2))
        (setq CCWdat3 (nth (1- i) apLst))
        (setq CCWdat4 (nth i apLst))
        (setq CCWblg (GetBulgefromLLR 
                       (list (car CCWdat1) CCWp2) 
                       (list (car CCWdat3) (car CCWdat4)) 
                       (cadr CCWdat2) 
                       T)
        )
        (setq apLst (subst (list CCWp2 CCWblg) CCWdat2 apLst))
      )   

      ; 3) 앙각정점리스트 병합 및 제외
      (setq CCWdat1 CCWdat3)
      (setq CCWdat2 CCWdat4)
      (setq CCWp2 (car CCWdat2))
      (setq CCWblg (GetBulgefromLLR 
                     (list (car CCWdat1) CCWp2) 
                     (list (car (car apLst)) (car (cadr apLst))) 
                     (cadr CCWdat2)
                     T) 
      )
      (setq apLst (subst (list CCWp2 CCWblg) CCWdat2 apLst))
      
      (setq i 0)
      (repeat (length apLst)
        (setq nowdat (nth i apLst))
        (if (listp (cadr nowdat))
          (progn
            (setq newdat (list (cadr nowdat) 0))
            (setq apLst (subst newdat nowdat apLst))
            (setq apLst (subst (list "EXCLUDE" "EXCLUDE") (nth (1+ i) apLst) apLst))
          )
        )
        (setq i (1+ i))
      )
      (setq apLst (vl-remove (list "EXCLUDE" "EXCLUDE") apLst))
      
      ; 4) 앙각선 생성
      (setq apcons (list 
                     (cons 0 "LWPOLYLINE")
                     (cons 100 "AcDbEntity")
                     (cons 100 "AcDbPolyline")
                     (cons 90 (length apLst))
                     (cons 38 0)
                     (cons 70 1)
                   )
      )
      (foreach yoso apLst
        (setq yoscon (cons 10 (car yoso)))
        (setq apcons (append apcons (list yoscon)))
        (if (/= (cadr yoso) 0) 
          (progn
            (setq yoscon (cons 42 (cadr yoso)))
            (setq apcons (append apcons (list yoscon)))
          )
        )        
      )
      (entmake apcons)
      (GetOutlineOfObj (entlast))
      (ssadd (entlast) ANGGAKss)
      
      ; 5) 고도확인용 텍스트생성
      (entmake (list 
                 (cons 0 "TEXT")
                 (cons 100 "AcDbEntity")
                 (cons 100 "AcDbText")
                 (cons 1 (rtos evchk 2 2))
                 (cons 7 "STANDARD")
                 (cons 10 (car (car apLst)))
                 (cons 11 (car (car apLst)))
                 (cons 40 txth)
                 (cons 72 0)
                 (cons 73 0)
               )
      )
      (ssadd (entlast) ANGGAKss)
      
      ; 6) 추가확인고도 확보(미확보시 종료)
      (princ (strcat "\n과정04. 고도" (rtos evchk 2 2) "지점의 앙각선 생성완료"))
      (setq evchk (getreal "\n앙각선을 확인할 고도 <>: "))
    ) 
  )

  ; 과정05. 명령이행 고지 및 하이라이트 제거
  (setq ANGGAKss (cadr (sssetfirst nil ANGGAKss)))
  (redraw entNm 4)
  (command "undo" "e")
  (setvar "CMDECHO" cmd)
  (princ (strcat "\n따라단! 주어진 조건에 따른 " kind " 생성완료"))
  (princ)
); defun 종료