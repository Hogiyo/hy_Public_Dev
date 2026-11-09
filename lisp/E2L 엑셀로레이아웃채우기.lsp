;=====================================================
;  E2L 엑셀로레이아웃채우기
;  만든이 김호영 (@hogiyo95)

;  Excel to Layout
;  csv파일을 읽어들여서 진행됩니다.
;  선으로 준비된 레이아웃을 기반으로
;  내용을 채워넣습니다.

;  제작: 2024.09.24
;=====================================================
;-----------------------------------------------------
; 함수설정
;-----------------------------------------------------
;   함수01. SeperateCSVstr
(defun SeperateCSVstr (blabla / lst stst ulaula)
  (setq lst nil)
  (setq stst (vl-string-search "," blabla))
  (while stst
    (setq ulaula (substr blabla 1 stst))
    (setq lst (cons ulaula lst))
    (setq blabla (substr blabla (+ stst 2)))
    (setq stst (vl-string-search "," blabla))
  )
  (setq lst (cons blabla lst))
  (reverse lst)
);함수01 defun 종료
;-----------------------------------------------------
;   함수02. hy_GetCSVdata 
(defun hy_GetCSVdata (csv / fn csvlst flag hlst1 hlst2 hstr str i)
  (setq fn (open csv "R"))
  (if fn 
    (progn
      (setq csvlst nil)
      (setq flag nil)
      (setq hlst2 nil)
      (while (setq hstr (read-line fn))
        (setq hlst1 (SeperateCSVstr hstr))
        (setq i 0)
        (repeat (length hlst1)
          (setq str (nth i hlst1))
          (if (= "" str)
            (if flag 
              (if (zerop i) 
                (setq flag (strcat flag "\n"))
                (setq flag (strcat flag ","))
              )
              (setq hlst2 (cons str hlst2))
            )
            (if flag 
              (if (= "\"" (substr str (strlen str)))
                (progn
                  (if (zerop i)
                    (setq flag (strcat flag "\n" (substr str 1 (1- (strlen str)))))
                    (setq flag (strcat flag "," (substr str 1 (1- (strlen str)))))
                  )
                  (setq hlst2 (cons flag hlst2))
                  (setq flag nil)
                )
                (if (zerop i)
                  (setq flag (strcat flag "\n" str))
                  (setq flag (strcat flag "," str))
                )
              )
              (if (= "\"" (substr str 1 1))
                (setq flag (substr str 2))
                (setq hlst2 (cons str hlst2))
              )
            )
          )
          (setq i (1+ i))
        )
        (if (not flag) 
          (progn
            (setq csvlst (cons (reverse hlst2) csvlst))
            (setq hlst2 nil)
          )
        )
      )
      (if flag 
        (progn
          (setq hlst2 (cons flag hlst2))
          (setq csvlst (cons (reverse hlst2) csvlst))
        )
      )
      (close fn)
      (reverse csvlst)
    )
    nil
  )
);함수02 defun 종료
;----------------------------------------------------- 
;   함수03. GetPolyVtx
(defun GetPolyVtx (EntLst / VLst)
  (setq VLst nil)
  (foreach yoso EntLst
    (if (= (car yoso) 10)
      (setq VLst (cons (cdr yoso) VLst))
    )
  )
  (reverse VLst)
);함수03 defun 종료
;-----------------------------------------------------
;   함수04. lib:IsPtInView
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
);함수04 defun 종료
;-----------------------------------------------------
;   함수05. lib:pt_extents
(defun lib:pt_extents (vlist / tmp)
  (setq tmp (mapcar '(lambda (x) (vl-remove-if 'null x))
                      (mapcar '(lambda (what) 
                                 (mapcar '(lambda (x) (nth what x)) vlist)
                               ) '(0 1 2)
                      )
            )
  )
  (list (mapcar '(lambda(x)(apply 'min x)) tmp)(mapcar '(lambda(x)(apply 'max x)) tmp))
);함수05 defun 종료
;-----------------------------------------------------
;   함수06. lib:Zoom2Lst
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
);함수06 defun 종료
;-----------------------------------------------------
;   함수07. ShowBlabla
(defun ShowBlabla (blabla / stst bla ulaula sted) 
  (setq ulaula "")
  (setq stst (vl-string-search "\\P" blabla))
  (while stst
    (setq bla (substr blabla 1 stst))
    (setq ulaula (strcat ulaula "/" bla))
    (setq blabla (substr blabla (+ stst 3)))
    (setq stst (vl-string-search "\\P" blabla))
  )
  (setq ulaula (strcat ulaula "/" blabla))

  (setq stst nil)
  (setq stst (vl-string-search "\\" ulaula))
  (while stst
    (setq blabla (substr ulaula 1 (1- stst)))
    (setq sted (vl-string-search ";" ulaula))
    (setq ulaula (substr ulaula (+ sted 2)))
    (setq ulaula (strcat blabla ulaula))
    (setq ulaula (vl-string-subst "" "}" ulaula))
    (setq stst (vl-string-search "\\" ulaula))
  )
  ulaula
);함수07 defun 종료
;-----------------------------------------------------
;   함수08. GetAreaCenter
(defun GetAreaCenter (pt hdObj / blabla i hdname
                      bndent entl mostL mostD mostR mostU 
                      bndss ptru ptld ptL ptD ptR ptU ptmc)
  (setvar 'CMDECHO 0)
  (setq i 0)
  (repeat (sslength hdObj)
    (setq hdname (ssname hdObj i))
    (setq i (1+ i))
    (vlax-put-property 
      (vlax-ename->vla-object hdname) 
      'Visible :vlax-false
    )
  )
  (setq bndss (ssadd))
  (setq entl (entlast))
  (vl-catch-all-apply 
    '(lambda (x) (command "-BOUNDARY" "A" "I" "Y" "" x "")) 
    (list pt)
  )
  (setq mostL nil)
  (setq mostD nil)
  (setq mostR nil)
  (setq mostU nil)
  (setq bndent (entnext entl))
  (if bndent  
    (progn
      (ssadd bndent bndss)
      (vla-GetBoundingBox (vlax-ename->vla-object bndent) 'ptld 'ptru)
      (setq ptld (vlax-safearray->list ptld))
      (setq ptru (vlax-safearray->list ptru))
      (setq mostL (car ptld))
      (setq mostD (cadr ptld))
      (setq mostR (car ptru))
      (setq mostU (cadr ptru))
      (while (entnext bndent)
        (setq bndent (entnext bndent))
        (ssadd bndent bndss)
        (vla-GetBoundingBox (vlax-ename->vla-object bndent) 'ptld 'ptru)
        (setq ptld (vlax-safearray->list ptld))
        (setq ptru (vlax-safearray->list ptru))
        (setq mostL (min mostL (car ptld)))
        (setq mostD (min mostD (cadr ptld)))
        (setq mostR (max mostR (car ptru)))
        (setq mostU (max mostU (cadr ptru)))
      )
      (command "ERASE" bndss "")
      (setq ptmc (list (/ (+ mostL mostR) 2) (/ (+ mostD mostU) 2)))
      (setq blabla nil)
    )
    (progn
      (setq blabla T)
      (setq ptmc pt)
    )
  )
  (setq i 0)
  (repeat (sslength hdObj)
    (setq hdname (ssname hdObj i))
    (setq i (1+ i))
    (vlax-put-property (vlax-ename->vla-object hdname) 'Visible :vlax-true)
  )
  (setq hdObj nil)
  (list ptmc blabla)
);함수08 defun 종료
;-----------------------------------------------------
;   함수09. BeSuitPnt
(defun BeSuitPnt (pnt1 pnt2 tol)
  (< (sqrt (+ (expt (- (car pnt2) (car pnt1)) 2) 
              (expt (- (cadr pnt2) (cadr pnt1)) 2)
           )
     ) 
     tol
  )
);함수09 defun 종료

;-----------------------------------------------------
; E2L 메인명령어설정
;-----------------------------------------------------
(defun c:E2L (/ *error* cmd lpr tol E2Lss option kw sty txth ent entdat kind linss
             xlst ylst dotlst i lin lindat vtxlst dat10 dat11 tmplst nowv prvv 
             file hydata sttnum j haeng txt prvx nxtx prvy nxty txtpnt minx maxx miny maxy
             hdObj entdat now01 now10 new10 mclist ptmc missMT hlm hld hbr)
  (setq cmd (getvar "CMDECHO"))
  (setq lpr (getvar "LUPREC"))
  (setq tol (/ (float 1) (expt 10 lpr)))
  (setq hlm (getvar 'HPISLANDDETECTIONMODE))
  (setq hld (getvar 'HPISLANDDETECTION))
  (setq hbr (getvar 'HPBOUNDRETAIN))
  (setvar "CMDECHO" 0)
  (command "UNDO" "BE")
  
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*") 
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if hlm (setvar 'HPISLANDDETECTIONMODE hlm))
    (if hld (setvar 'HPISLANDDETECTION hld))
    (if hbr (setvar 'HPBOUNDRETAIN hbr))
    (if hdObj 
      (progn
        (setq i 0)
        (repeat (sslength hdObj)
          (setq hdname (ssname hdObj i))
          (setq i (1+ i))
          (vlax-put-property (vlax-ename->vla-object hdname) 'Visible :vlax-true)
        )
      )
    )
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ)
  ); 에러대응 함수설정
  
  (vl-load-com)
  (setq E2Lss (ssadd))
  (if E2Ltxt
    (progn
      (setq option "\n저장된 예시글꼴을 사용할까요? [예(Y)/아니오(N)] <Y>:")
      (setq kw (strcase (getstring option)))
      (if (/= kw "N") (setq kw "Y"))
      (if (= kw "Y") 
        (progn
          (setq sty (car E2Ltxt))
          (setq txth (cadr E2Ltxt))
        )
        (setq E2Ltxt nil)
      )
      (setq kw nil)
    )
  )
  (if (not E2Ltxt)
    (progn
      (setq ent (car (entsel "\n예시 글꼴이 있나요?")))
      (if ent 
        (progn
          (setq entdat (entget ent))
          (setq kind (cdr (assoc 0 entdat)))
          (if (or (= kind "TEXT") (= kind "MTEXT"))
            (progn
              (setq sty (cdr (assoc 7 entdat)))
              (setq txth (cdr (assoc 40 entdat)))
              (setq E2Ltxt (list sty txth))
            )
          )
        )
      )
    )
  )
  (if (not sty) (setq sty (getvar "TEXTSTYLE")))
  (if (not txth) 
    (setq txth (getreal (strcat "\n텍스트 높이 입력 <" (rtos (getvar "textsize") 2 2) ">:"))) 
  )
  
  (princ "\n\"LINE\"으로 된 객체들을 선택해주세요")
  (setq linss (ssget (list (cons 0 "LINE,LWPOLYLINE"))))
  (setq xlst nil)
  (setq ylst nil)
  (setq dotlst nil)
  (if linss
    (progn
      (setq i 0)
      (repeat (sslength linss)
        (setq lin (ssname linss i))
        (setq lindat (entget lin))
        (if (= "LINE" (cdr (assoc 0 lindat)))
          (progn
            (setq dat10 (cdr (assoc 10 lindat)))
            (setq dat11 (cdr (assoc 11 lindat)))
          )
          (progn
            (setq vtxlst (GetPolyVtx lindat))
            (setq dat10 (car vtxlst))
            (setq dat11 (last vtxlst))
          )
        )
        (if (equal (car dat10) (car dat11) tol)
          (setq xlst (cons (car dat10) xlst))
          (setq ylst (cons (cadr dat10) ylst))
        )
        (setq dotlst (cons dat10 dotlst))
        (setq dotlst (cons dat11 dotlst))
        (setq i (1+ i))
      )
    )
    (progn
      (princ "\n\"LINE\"으로 된 객체들을 선택해주세요")
      (exit)
    )
  )
  (setq tmplst (vl-sort xlst '(lambda (a b) (< a b))))
  (setq xlst nil)
  (setq i 0)
  (repeat (length tmplst)
    (setq nowv (nth i tmplst))
    (if (zerop i)
      (setq xlst (cons nowv xlst))
      (if (> nowv (+ prvv tol))
        (setq xlst (cons nowv xlst))
      )
    )
    (setq i (1+ i))
    (setq prvv nowv)
  )
  (setq xlst (reverse xlst))
  (setq tmplst (vl-sort ylst '(lambda (a b) (> a b))))
  (setq ylst nil)
  (setq i 0)
  (repeat (length tmplst)
    (setq nowv (nth i tmplst))
    (if (zerop i)
      (setq ylst (cons nowv ylst))
      (if (< nowv (- prvv tol))
        (setq ylst (cons nowv ylst))
      )
    )
    (setq i (1+ i))
    (setq prvv nowv)
  )
  (setq ylst (reverse ylst))
  
  (setq file (getfiled "CSV파일을 선택해주세요" (getvar 'dwgprefix) "csv" 16))
  (setq hydata (hy_GetCSVdata file))

  (if (not E2Lnum)
    (setq E2Lnum 1)
  )
  (setq sttnum (getint (strcat "\n몇행부터 입력하시렵니까?<"(itoa E2Lnum)">: ")))
  (if (not sttnum) 
    (setq sttnum E2Lnum)
  )
  
  (setq i 0)
  (repeat (1- (length ylst))
    (setq haeng (nth (+ i (1- sttnum)) hydata))
    (if haeng
      (progn
        (setq j 0)
        (repeat (1- (length xlst))
          (setq txt (nth j haeng))
          (if txt 
            (if (/= "" txt)
              (progn
                (setq prvx (nth j xlst))
                (setq nxtx (nth (1+ j) xlst))
                (setq prvy (nth i ylst))
                (setq nxty (nth (1+ i) ylst))
                (setq txtpnt (list (/ (+ prvx nxtx) (float 2)) (/ (+ prvy nxty) (float 2))))
                (entmake (list (cons 0 "MTEXT")
                               (cons 100 "AcDbEntity")
                               (cons 100 "AcDbMText")
                               (cons 1 txt)
                               (cons 7 sty)
                               (cons 10 txtpnt)
                               (cons 40 txth)
                               (cons 71 5)
                               (cons 73 2)
                         )
                )
                (ssadd (entlast) E2Lss)
              )
            )
          )
          (setq j (1+ j))
        )
      )
    )
    (setq i (1+ i))
  )
  (setq E2Lnum (+ sttnum i))
  
  (setq option "\n글자 오와열 한 번 더 맞춰드릴까요?(오래걸릴지도) [예(Y)/아니오(N)] <N>:")
  (setq kw (strcase (getstring option)))
  (if (not kw) (setq kw "N"))
  (if (= kw "Y")
    (progn
      (lib:Zoom2Lst dotlst)
      (setq minx (apply 'min (mapcar 'car dotlst)))
      (setq maxx (apply 'max (mapcar 'car dotlst)))
      (setq miny (apply 'min (mapcar 'cadr dotlst)))
      (setq maxy (apply 'max (mapcar 'cadr dotlst)))
      (setq hdObj (ssget "C" (list minx miny) (list maxx maxy) (list (cons 0 "text,mtext"))))
      ;(princ (strcat "\n" (itoa (sslength hdObj)) "," (itoa (sslength E2Lss))))
      (if hlm (setvar 'HPISLANDDETECTIONMODE 1))
      (setvar 'HPISLANDDETECTION 2)
      (setvar 'HPBOUNDRETAIN 1)
      (setq i 0)
      (setq missMT "")
      (setq ptmc nil)
      (repeat (sslength E2Lss)
        (setq entdat (entget (ssname E2Lss i)))
        (setq now01 (assoc 1 entdat));여러줄문자 내용
        (setq now10 (assoc 10 entdat));여러줄문자 삽입점좌표
        (setq mclist (GetAreaCenter (cdr now10) hdObj))
        (setq ptmc (car mclist))
        (if (cadr mclist) 
          (if (= (strlen missMT) 0)
            (setq missMT (strcat "\n\"" (ShowBlabla (cdr now01)) "\""))
            (setq missMT (strcat missMT "하고, \"" (ShowBlabla (cdr now01)) "\""))
          )
        )
        (setq new10 (cons 10 ptmc))
        (if (not (BeSuitPnt (cdr now10) (cdr new10) tol))
          (progn
            (setq entdat (subst new10 now10 entdat))
            (entmod entdat)
          )
        )
        (setq i (1+ i))
      )
      (if hlm (setvar 'HPISLANDDETECTIONMODE hlm))
      (setvar 'HPISLANDDETECTION hld)
      (setvar 'HPBOUNDRETAIN hbr)
      (setq hdObj nil)
      (if (> (strlen missMT) 0)
        (princ (strcat missMT "(은)는 영역확인이 안되네요? ㅎㅎ;"))
      )
      (princ)
    )
  )

  (setq E2Lss (cadr (sssetfirst nil E2Lss)))
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ)
);defun 종료