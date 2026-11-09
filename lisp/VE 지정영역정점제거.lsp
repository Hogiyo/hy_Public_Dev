;=====================================================
;  VE 지정영역정점제거
;  만든이 김호영 (@hogiyo95)

;  Vertex Erase
;  선택한 폴리선, 와이프아웃, 
;  스플라인, 그리고 해치의
;  지정 영역 내의 정점을 제거합니다.

;  제작: 2025.04.03
;=====================================================
;   함수01. SaigapCheck
(defun SaigapCheck (target bnd1 bnd2)
  (if (or 
        (and (> target bnd1) (< target bnd2)) 
        (and (< target bnd1) (> target bnd2))
      )
  T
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
;   함수03. hy_GetEllipsePntbyAng
(defun hy_GetEllipsePntbyAng (cen majrad minrad theta alpha / xc yc sintheta costheta
                              sikA sikB sikC sikD sikE xv yv giulgi)
  (setq xc (car cen))
  (setq yc (cadr cen))
  (setq sintheta (sin theta))
  (setq costheta (cos theta))
  (setq sikA (+ (* (expt minrad 2) (expt costheta 2)) (* (expt majrad 2) (expt sintheta 2))))
  (setq sikB (+ (* (expt minrad 2) (expt sintheta 2)) (* (expt majrad 2) (expt costheta 2))))
  (setq sikC (* 2 costheta sintheta (- (expt minrad 2) (expt majrad 2))))
  (setq sikD (- (* (expt majrad 2) (expt minrad 2))))
  (while (not (<= (- pi) alpha pi))
    (cond 
      ((< alpha (- pi)) (setq alpha (+ alpha (* 2 pi))))
      ((> alpha pi) (setq alpha (- alpha (* 2 pi))))
    )
  )
  (cond
    ((= alpha 0) 
     (progn
       (setq xv (sqrt (/ (- sikD) (float sikA))))
       (setq yv 0)
    ));xv는 양수, yv는 0
    ((= alpha (/ pi 2)) 
     (progn
       (setq xv 0)
       (setq yv (sqrt (/ (- sikD) (float sikB))))
    ));xv는 0, yv는 양수
    ((= alpha pi) 
     (progn
       (setq xv (- (sqrt (/ (- sikD) (float sikA)))))
       (setq yv 0)
    ));xv는 음수, yv는 0
    ((= alpha (/ pi -2)) 
     (progn
       (setq xv 0)
       (setq yv (- (sqrt (/ (- sikD) (float sikB)))))
    ));xv는 0, yv는 음수
    ((< (/ pi -2) alpha (/ pi 2)) 
     (progn
       (setq giulgi (/ (float (sin alpha)) (cos alpha)))
       (setq sikE (+ sikA (* sikB (expt giulgi 2)) (* sikC giulgi)))
       (setq xv (sqrt (/ (- sikD) (float sikE))))
       (setq yv (* giulgi xv))
    ));xv는 양수
    (T
     (progn
       (setq giulgi (/ (float (sin alpha)) (cos alpha)))
       (setq sikE (+ sikA (* sikB (expt giulgi 2)) (* sikC giulgi)))
       (setq xv (- (sqrt (/ (- sikD) (float sikE)))))
       (setq yv (* giulgi xv))
    ));xv는 음수
  )
  (list (+ xv xc) (+ yv yc))
);함수03 defun 종료
;-----------------------------------------------------
;   함수04. HatchDataSplit
(defun HatchDataSplit (entdat / hdatlst i loop dat)
  (setq hdatlst nil)
  (setq i 0)
  (setq loop nil)
  (repeat (length entdat)
    (setq dat (nth i entdat))
    (if (or (= 92 (car dat)) (= 75 (car dat)))
      (progn
        (setq hdatlst (cons (reverse loop) hdatlst))
        (setq loop nil)
      )
    )
    (setq loop (cons dat loop))
    (setq i (1+ i))
  )
  (setq hdatlst (cons (reverse loop) hdatlst))
  (reverse hdatlst)
);함수04 defun 종료
;-----------------------------------------------------
;   함수05. hy_HatchLoopEdit
(defun hy_HatchLoopEdit (loop minx maxx miny maxy / dat92 loopdatlst side flag i dat 
                         header footer newloopdatlst pnt0 newside oldstp dat72 dat10 
                         dat11 dat40 dat50 dat51 dat73 stp edp majrad minrad theta 
                         dat10lst dat93 vtxdat new93)
  (setq dat92 (cdr (assoc 92 loop)))
  (if (zerop (logand dat92 2))
    (progn
      (setq loopdatlst nil)
      (setq side nil)
      (setq flag nil)
      (setq i 0)
      (repeat (length loop)
        (setq dat (nth i loop))
        (cond
          ((= 72 (car dat)) 
           (progn
             (setq loopdatlst (cons (reverse side) loopdatlst))
             (setq side nil)
             (if (= 4 (cdr dat))
               (setq flag T)
             )
          ))
          ((= 97 (car dat)) 
           (if flag
             (setq flag nil)
             (progn
               (setq loopdatlst (cons (reverse side) loopdatlst))
               (setq side nil)
             )
          ))
        )
        (setq side (cons dat side))
        (setq i (1+ i))
      )
      (setq loopdatlst (cons (reverse side) loopdatlst))
      (setq loopdatlst (reverse loopdatlst))
      (setq header (car loopdatlst))
      (setq footer (last loopdatlst))
      (setq loopdatlst (cdr (reverse (cdr (reverse loopdatlst)))))
      (setq newloopdatlst nil)
      (setq pnt0 nil)
      (setq newside nil)
      (setq oldstp nil)
      (setq i 0)
      (repeat (length loopdatlst)
        (setq side (nth i loopdatlst))
        (setq dat72 (cdr (assoc 72 side)))
        (cond
          ((= dat72 1) 
           (progn
             (setq dat10 (cdr (assoc 10 side)));시작점
             (setq dat11 (cdr (assoc 11 side)));끝점
             (setq stp dat10)
             (setq edp dat11)
          ))
          ((= dat72 2) 
           (progn
             (setq dat10 (cdr (assoc 10 side)));중심점
             (setq dat40 (cdr (assoc 40 side)));반지름
             (setq dat50 (cdr (assoc 50 side)));시작각도
             (setq dat51 (cdr (assoc 51 side)));끝각도
             (setq dat73 (cdr (assoc 73 side)));반시계
             (if (zerop dat73)
               (progn
                 (setq dat50 (- dat50))
                 (setq dat51 (- dat51))
               )
             )
             (setq stp (polar dat10 dat50 dat40))
             (setq edp (polar dat10 dat51 dat40))
             ;(entmake (list (cons 0 "LINE") (cons 62 1) (cons 10 stp) (cons 11 edp)))
          ))
          ((= dat72 3) 
           (progn
             (setq dat10 (cdr (assoc 10 side)));중심점
             (setq dat11 (cdr (assoc 11 side)));중심점기준 장축끝점
             (setq majrad (sqrt (+ (expt (car dat11) 2) (expt (cadr dat11) 2))))
             (setq theta (angle (list 0 0) dat11))
             (setq dat40 (cdr (assoc 40 side)));장축기준 단축비율
             (setq minrad (* majrad dat40))
             (setq dat50 (cdr (assoc 50 side)));시작각도
             (setq dat51 (cdr (assoc 51 side)));끝각도
             (setq dat73 (cdr (assoc 73 side)));반시계
             ;(princ "\ntheta는 ")(princ (/ theta pi))(princ "*pi")
             (if (zerop dat73)
               (progn
                 (setq dat50 (- theta dat50))
                 (setq dat51 (- theta dat51))
               )
               (progn
                 (setq dat50 (+ theta dat50))
                 (setq dat51 (+ theta dat51))
               )
             )
             (setq stp (hy_GetEllipsePntbyAng dat10 majrad minrad theta dat50))
             (setq edp (hy_GetEllipsePntbyAng dat10 majrad minrad theta dat51))
             ;(entmake (list (cons 0 "LINE") (cons 62 1) (cons 10 stp) (cons 11 edp)))
          ))
          ((= dat72 4) 
           (progn
             (setq dat96 (cdr (assoc 96 side)))
             (setq dat10lst (GetPolydata side 10))
             (setq stp (car dat10lst))
             (setq edp (last dat10lst))
             ;(setq side (hy_HatchSplineEdit side minx maxx miny maxy))
          ))
        )
        (if (and (< minx (car stp) maxx) 
                 (< miny (cadr stp) maxy)
            )
          (if (not
                (and (< minx (car edp) maxx) 
                     (< miny (cadr edp) maxy)
                )
              )
            (if oldstp
              (progn
                (setq newside (list (cons 72 1) (cons 10 oldstp) (cons 11 edp)))
                (setq newloopdatlst (cons newside newloopdatlst))
                (setq oldstp nil)
              )
            )
          )
          (progn
            (if (not pnt0)
              (setq pnt0 stp)
            )
            (if (and (< minx (car edp) maxx) 
                     (< miny (cadr edp) maxy)
                )
              (setq oldstp stp)
              (setq newloopdatlst (cons side newloopdatlst))
            )
          )
        )
        (setq i (1+ i))
      )
      (if oldstp
        (if pnt0
          (progn
            (setq newside (list (cons 72 1) (cons 10 oldstp) (cons 11 pnt0)))
            (setq newloopdatlst (cons newside newloopdatlst))
          )
          (princ "\npnt0가 없다고?")
        )
      )
      (setq newloopdatlst (reverse newloopdatlst))
      
      (princ (strcat "\n제거된 정점 " (itoa (- (length loopdatlst) (length newloopdatlst))) "EA"))
      (if (> (length newloopdatlst) 1)
        (setq newloop (append (list header) newloopdatlst (list footer)))
        (setq newloop nil)
      )
      ;(princ "\nnewloopdatlst: ")
      ;(princ newloopdatlst)
    );모서리 경계유형
    (progn
      (setq dat73 (cdr (assoc 73 loop)));개폐여부
      (if (zerop dat73) 
        (progn
          (princ "\n열린영역")
          (setq dat93 (cdr (assoc 93 loop)));정점개수
          (setq loopdatlst nil)
          (setq vtxdat nil)
          (setq i 0)
          (repeat (length loop)
            (setq dat (nth i loop))
            (if (or (= 10 (car dat)) (= 97 (car dat)))
              (progn
                ;(princ "\nvtxdat:")
                ;(princ (reverse vtxdat))
                (setq loopdatlst (cons (reverse vtxdat) loopdatlst))
                (setq vtxdat nil)
              )
            )
            (setq vtxdat (cons dat vtxdat))
            (setq i (1+ i))
          )
          (setq loopdatlst (cons (reverse vtxdat) loopdatlst))
          (setq loopdatlst (reverse loopdatlst))
          (setq header (car loopdatlst))
          (setq footer (last loopdatlst))
          (setq loopdatlst (cdr (reverse (cdr (reverse loopdatlst)))))
          (setq newloop (append (list header) loopdatlst (list footer)))
          ;(setq newloop loop)잘못됨
        )
        (progn
          (setq dat93 (cdr (assoc 93 loop)));정점개수
          (setq loopdatlst nil)
          (setq vtxdat nil)
          (setq i 0)
          (repeat (length loop)
            (setq dat (nth i loop))
            (if (or (= 10 (car dat)) (= 97 (car dat)))
              (progn
                ;(princ "\nvtxdat:")
                ;(princ (reverse vtxdat))
                (setq loopdatlst (cons (reverse vtxdat) loopdatlst))
                (setq vtxdat nil)
              )
            )
            (setq vtxdat (cons dat vtxdat))
            (setq i (1+ i))
          )
          (setq loopdatlst (cons (reverse vtxdat) loopdatlst))
          (setq loopdatlst (reverse loopdatlst))
          (setq header (car loopdatlst))
          (setq footer (last loopdatlst))
          (setq loopdatlst (cdr (reverse (cdr (reverse loopdatlst)))))
          ;;;;;;;;;;;;;;;;;;
          ;(setq dat10lst (GetPolydata loop 10))
          ;(princ "\ndat10lst: ")
          ;(princ dat10lst)
          ;(entmake (vl-list* (cons 0 "LWPOLYLINE") 
          ;                   (cons 100 "AcDbEntity")
          ;                   (cons 100 "AcDbPolyline")
          ;                   (cons 62 1)
          ;                   (cons 90 (length dat10lst))
          ;                   (cons 38 0)
          ;                   (cons 70 1)
          ;                   (mapcar '(lambda (x) (cons 10 x)) dat10lst)
          ;         )
          ;)
          ;;;;;;;;;;;;;;;;;;
          (setq newloopdatlst nil)
          (setq i 0)
          (repeat (length loopdatlst)
            (setq vtxdat (nth i loopdatlst))
            (setq dat10 (cdr (assoc 10 vtxdat)))
            (if (not
                  (and (< minx (car dat10) maxx) 
                       (< miny (cadr dat10) maxy)
                  )
                )
              (setq newloopdatlst (cons vtxdat newloopdatlst))
            )
            (setq i (1+ i))
          )
          (setq newloopdatlst (reverse newloopdatlst))
          (setq new93 (length newloopdatlst))
          (princ (strcat "\n제거된 정점 " (itoa (- dat93 new93)) "EA"))
          (cond
            ((<= new93 1) (setq newloop nil))
            ((= dat93 new93) (setq newloop (append (list header) loopdatlst (list footer))))
            (T 
             (progn
               (setq header (subst (cons 93 new93) (cons 93 dat93) header))
               (setq newloop (append (list header) newloopdatlst (list footer)))
               ;(princ "\nnewloop: ")
               ;(princ newloop)
            ))
          )
        )
      )   
    );폴리선 경계유형
  )
  newloop
);함수05 defun 종료
;-----------------------------------------------------
;   함수06. TransVtxlst
(defun TransVtxlst (vtxlst j k / i vtx translst)
  (setq i 0)
  (setq translst nil)
  (repeat (length vtxlst)
    (setq vtx (nth i vtxlst))
    (setq translst (cons (trans vtx j k) translst))
    (setq i (1+ i))
  )
  (reverse translst)
);함수06 defun 종료
;-----------------------------------------------------
;   함수07. GetWipeoutWCSVtx
(defun GetWipeoutWCSVtx (vtx dx dy dat11 dat12 / xv yv)
  (setq xv (+ (car vtx) 0.5))
  (setq yv (- (cadr vtx) 0.5))
  (list (+ dx (* xv (car dat11)) (* yv (car dat12)))
        (+ dy (* xv (- (cadr dat11))) (* yv (- (cadr dat12))))
  )
);함수07 defun 종료
;-----------------------------------------------------
;   함수08. AddWipeoutLastPnt
(defun AddWipeoutLastPnt (oldentdat first / i newentdat flag last14)
  (setq i 0)
  (setq newentdat nil)
  (setq flag nil)
  (repeat (length oldentdat)
    (setq dat (nth i oldentdat))
    (if (= 14 (car dat))
      (setq flag T)
      (progn 
        (if flag 
          (progn
            (setq last14 (cons 14 first))
            (setq newentdat (cons last14 newentdat))
          )
        )
        (setq flag nil)
      )
    )
    (setq newentdat (cons dat newentdat))
    (setq i (1+ i))
  )
  (reverse newentdat)
);함수08 defun 종료
;-----------------------------------------------------
; VE 명령어설정
;-----------------------------------------------------
(defun c:VE (/ *error* press cmd osm blm VEss i ent kind pnt1 pnt2 maxx minx maxy miny
             entdat vtxlst vtx j count dat90 transvtx dat10 dx dy dat11 dat12 dat91 flag first
             copy header footer looplst newlooplst loop hdatlst)
  (setq press (ssget "I"))
  (princ "\n지정영역 정점제거 명령 접수!")
  (vl-load-com)
  (setq cmd (getvar "CMDECHO"))
  (setq osm (getvar "OSMODE"))
  (setq blm (getvar "BLIPMODE"))
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setq i 0)
    (if VEss
      (repeat (sslength VEss)
        (setq ent (ssname VEss i))
        (redraw ent 4)
        (setq i (1+ i))
      )
    )
    (setvar "OSMODE" osm)
    (setvar "BLIPMODE" blm)
    (setvar "CMDECHO" 0)
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ)
  )
  (setvar "CMDECHO" 0)
  (command "UNDO" "BE")
  (if press
    (progn
      (setq VEss (ssadd))
      (setq i 0)
      (repeat (sslength press)
        (setq ent (ssname press i))
        (setq kind (cdr (assoc 0 (entget ent))))
        (if (or (= kind "LWPOLYLINE") (= kind "HATCH") 
                (= kind "SPLINE") (= kind "WIPEOUT")
            )
          (ssadd ent VEss)
        )
        (setq i (1+ i))
      )
    )
    (setq VEss (ssget (list (cons -4 "<OR") (cons 0 "LWPOLYLINE") (cons 0 "HATCH") 
                            (cons 0 "SPLINE") (cons 0 "WIPEOUT") (cons -4 "OR>")
                      )
               )
    )
  )
  (setq i 0)
  (repeat (sslength VEss)
    (setq ent (ssname VEss i))
    (redraw ent 3)
    (setq i (1+ i))
  )
  (setvar "OSMODE" 0)
  (setvar "BLIPMODE" 0)
  (setq pnt1 (getpoint "\n정점제거영역 설정"))
  (setq pnt2 (getcorner pnt1 "\n나머지 한 점"))
  (setq pnt1 (trans pnt1 1 0))
  (setq pnt2 (trans pnt2 1 0))
  (setq maxx (max (car pnt1) (car pnt2)))
  (setq minx (min (car pnt1) (car pnt2)))
  (setq maxy (max (cadr pnt1) (cadr pnt2)))
  (setq miny (min (cadr pnt1) (cadr pnt2)))
  (setq i 0)
  (repeat (sslength VEss)
    (setq ent (ssname VEss i))
    (setq entdat (entget ent))
    (setq kind (cdr (assoc 0 entdat)))
    (cond 
      ((= kind "LWPOLYLINE") 
       (progn
         (setq vtxlst (GetPolydata entdat 10))
         (setq count 0)
         (setq j 0)
         (repeat (length vtxlst)
           (setq vtx (nth j vtxlst))
           (if (and (< minx (car vtx) maxx) 
                    (< miny (cadr vtx) maxy)
               )
             (progn
               (setq entdat (subst nil (cons 10 vtx) entdat))
               (setq count (1+ count))
             )
           )
           (setq j (1+ j))
         )
         (setq entdat (vl-remove nil entdat))
         (if (not (zerop count))
           (progn
             (setq dat90 (cdr (assoc 90 entdat)))
             (setq entdat (subst (cons 90 (- dat90 count)) (cons 90 dat90) entdat))
           )
         )
         (entmod entdat)
         (entupd ent)
      ))
      ((= kind "HATCH") 
       (progn
         (setq copy (vlax-vla-object->ename (vla-copy (vlax-ename->vla-object ent))))
         (command "DRAWORDER" copy "" "A" ent "")
         (command "ERASE" ent "")
         (setq ent copy)
         (setq entdat (entget ent))
         (setq hdatlst (HatchDataSplit entdat))
         (setq header (car hdatlst))
         (setq footer (last hdatlst))
         (setq looplst (cdr (reverse (cdr (reverse hdatlst)))))
         (setq newlooplst nil)
         (setq count 0)
         (setq j 0)
         (repeat (length looplst)
           (setq loop (nth j looplst))
           (setq loop (hy_HatchLoopEdit loop minx maxx miny maxy))
           (if loop
             (setq newlooplst (cons loop newlooplst))
             (setq count (1+ count))
           )
           (setq j (1+ j))
         )
         (setq newlooplst (reverse newlooplst))
         (setq newlooplst (vl-remove nil newlooplst))
         (setq newlooplst (apply 'append newlooplst))
         (setq newlooplst (vl-remove nil newlooplst))
         (setq newlooplst (apply 'append newlooplst))
         (setq entdat (append header newlooplst footer))
         (if (> count 0)
           (progn
             (princ "\n위상의 변화")
             (setq dat91 (cdr (assoc 91 entdat)))
             (if (< count dat91)
               (progn
                 (setq entdat (subst (cons 91 (- dat91 count)) (cons 91 dat91) entdat))
                 (entmod entdat)
                 (entupd ent)
               )
               (command "ERASE" ent "")
             )
           )
           (progn
             (entmod entdat)
             (entupd ent)
           )
         )
      ))
      ((= kind "SPLINE") 
       (progn
         (setq vtxlst (GetPolydata entdat 10))
         (setq j 0)
         (repeat (length vtxlst)
           (setq vtx (nth j vtxlst))
           (if (and (< minx (car vtx) maxx) 
                    (< miny (cadr vtx) maxy)
               )
             (setq entdat (subst nil (cons 10 vtx) entdat))
           )
           (setq j (1+ j))
         )
         (setq vtxlst (GetPolydata entdat 11))
         (setq j 0)
         (repeat (length vtxlst)
           (setq vtx (nth j vtxlst))
           (if (and (< minx (car vtx) maxx) 
                    (< miny (cadr vtx) maxy)
               )
             (setq entdat (subst nil (cons 11 vtx) entdat))
           )
           (setq j (1+ j))
         )
         (setq entdat (vl-remove nil entdat))
         (entmod entdat)
         (entupd ent)
      ))
      ((= kind "WIPEOUT") 
       (progn
         (setq vtxlst (GetPolydata entdat 14))
         (setq dat10 (cdr (assoc 10 entdat)))
         (setq dx (car dat10))
         (setq dy (cadr dat10))
         (setq dat11 (cdr (assoc 11 entdat)))
         (setq dat12 (cdr (assoc 12 entdat)))
         (setq count 0)
         (setq first nil)
         (setq flag nil)
         (setq j 0)
         (repeat (length vtxlst)
           (setq vtx (nth j vtxlst))
           (setq transvtx (GetWipeoutWCSVtx vtx dx dy dat11 dat12))
           (if (and (< minx (car transvtx) maxx) 
                    (< miny (cadr transvtx) maxy)
               )
             (progn
               (if (zerop j) (setq flag T))
               (setq entdat (subst nil (cons 14 vtx) entdat))
               (setq count (1+ count))
             )
             (if (not first)
               (setq first vtx)
             )
           )
           (setq j (1+ j))
         )
         (setq entdat (vl-remove nil entdat))
         (setq entdat (subst (cons 71 2) (assoc 71 entdat) entdat))
         (if (not (zerop count))
           (progn
             (if flag
               (setq entdat (AddWipeoutLastPnt entdat first))
             )
             (setq dat91 (cdr (assoc 91 entdat)))
             (setq entdat (subst (cons 91 (- dat91 count)) (cons 91 dat91) entdat))
           )
         )
         (entmod entdat)
         (entupd ent)
      ))
    )
    (setq i (1+ i))
  )

  (setq i 0)
  (repeat (sslength VEss)
    (setq ent (ssname VEss i))
    (redraw ent 4)
    (setq i (1+ i))
  )
  (setvar "OSMODE" osm)
  (setvar "BLIPMODE" blm)
  (setq VEss (cadr (sssetfirst nil VEss)))
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ "\n빠밤! 지정영역 정점제거 완료!")
  (princ)
); defun 종료

