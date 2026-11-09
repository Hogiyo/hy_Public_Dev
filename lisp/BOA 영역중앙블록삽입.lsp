;=====================================================
;  BOA 영역중앙블록삽입
;  만든이 김호영 (@hogiyo95)

;  선택한 블록을 지정영역의 중앙에 삽입합니다.
;  (B) 직사각형의 중앙정렬
;  (A) 영역 내부점선택
;  (V) 점선택
;  (T) 격자선택 일괄진행
;  옵션 (B), (A), (V)는 계속 선택할 수 있으며 
;  엔터또는 스페이스바로 종료합니다.
;  옵션 (T)는 수직수평에 한하여 선택한 객체끼리
;  이루는 모든 영역의 중앙에 블록을 삽입합니다.
;  옵션의 초기값은 (B)로 설정하였습니다.

;  제작: 2024.11.11
;=====================================================

;-----------------------------------------------------
;   함수01. GetAreaCenter
(defun GetAreaCenter (pt hdObj / blabla i hdname
                      bndent entl mostL mostD mostR mostU 
                      bndss ptru ptld ptL ptD ptR ptU ptmc)
  (setvar 'CMDECHO 0)
  (setq i 0)
  (if hdObj
    (repeat (sslength hdObj)
      (setq hdname (ssname hdObj i))
      (setq i (1+ i))
      (vlax-put-property 
        (vlax-ename->vla-object hdname) 
        'Visible :vlax-false
      )
    )
  )
  (setq bndss (ssadd))
  (setq entl (entlast))
  (vl-catch-all-apply 
    '(lambda (x) (command "-BOUNDARY" "A" "O" "P" "I" "Y" "" x "")) 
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
  (if hdObj
    (repeat (sslength hdObj)
      (setq hdname (ssname hdObj i))
      (setq i (1+ i))
      (vlax-put-property (vlax-ename->vla-object hdname) 'Visible :vlax-true)
    )
  )
  (list ptmc blabla)
);함수01 defun 종료
;-----------------------------------------------------
;   함수02. BeSuitPnt
(defun BeSuitPnt (pnt1 pnt2 tol)
  (< (sqrt (+ (expt (- (car pnt2) (car pnt1)) 2) 
              (expt (- (cadr pnt2) (cadr pnt1)) 2)
           )
     ) 
     tol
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
; BOA 명령어설정
;-----------------------------------------------------
(defun C:BOA (/ *error* cmd osm blm cpm lpr tol hlm hld hbr hdObj i hdname blk blkdat blkpnt 
              option kw BOAss flag ptmc ptlu ptrd pnt mclist ent entdat
              linss xlst ylst oddllst okoddllst lin lindat dat10 dat11 vtxlst j 
              tmplst nowv prvv chkpntlst nowx prvx nowy prvy cenx ceny blkpntlst bpresult)
  (setq cmd (getvar "CMDECHO"))
  (setq osm (getvar "OSMODE"))
  (setq blm (getvar "BLIPMODE"))
  (setq cpm (getvar "COPYMODE"))
  (setq lpr (getvar "LUPREC"))
  (setq tol (/ (float 1) (expt 10 lpr)))
  (princ "\n영역중앙 블록삽입 명령접수!")
  (command "UNDO" "BE")
  
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (redraw blk 4)
    (setvar "CMDECHO" 0)
    (setvar "OSMODE" osm)
    (setvar "BLIPMODE" blm)
    (setvar "COPYMODE" cpm)
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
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
    (princ)
  )
  
  (vl-load-com)

  ; 배치할 블록 선택
  (setq blk nil)
  (while (not blk)
    (setq blk (car (entsel "\n배치할 블록선택")))
    (setq blkdat (entget blk))
    (if (= (cdr (assoc 0 blkdat)) "INSERT")
      (setq blkpnt (cdr (assoc 10 blkdat)))
      (progn
        (setq option "\n선택한 객체는 블록이 아닙니다. 그래도 ㄱ? [예(Y)/아니오(N)] <N>:")
        (setq kw (strcase (getstring option)))
        (if (= kw "Y")
          (setq blkpnt (cdr (assoc 10 blkdat)))
          (setq blk nil)
        )
      )
    )
  )
  (redraw blk 3)
  
  ; 사용자로부터 옵션확보
  (setq kw nil)
  (if (not oldBOA) (setq oldBOA "B"))
  (setq option (strcat "\n옵션을 골라주세요[박스중앙(B)/영역내부점(A)/점선택(V)/일괄(T)] <" oldBOA ">:"))
  (setq kw (strcase (getstring option)))
  (if (and (/= kw "B") (/= kw "A") (/= kw "V") (/= kw "T"))
    (setq kw oldBOA); oldBOA는 전역변수
    (setq oldBOA kw)
  )
  (setq BOAss (ssadd))
  (if (or (= kw "A") (= kw "T"))
    (progn
      (setq hlm (getvar 'HPISLANDDETECTIONMODE))
      (setq hld (getvar 'HPISLANDDETECTION))
      (setq hbr (getvar 'HPBOUNDRETAIN))
      (if hlm (setvar 'HPISLANDDETECTIONMODE 1))
      (setvar 'HPISLANDDETECTION 2)
      (setvar 'HPBOUNDRETAIN 1)
      (setq hdObj nil)
    )
    (setq hdObj nil)
  )
  (setq flag nil)
  (if (= kw "T")
    (progn
      (princ "\n영역을 확보할 객체를 선택해주세요!(수직수평만 가능)")
      (setq linss (ssget (list (cons 0 "LINE,LWPOLYLINE"))))
      (setq xlst nil)
      (setq ylst nil)
      (setq oddllst nil)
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
                (cond
                  ((equal (car dat10) (car dat11) tol) (setq xlst (cons (car dat10) xlst)))
                  ((equal (cadr dat10) (cadr dat11) tol) (setq ylst (cons (cadr dat10) ylst)))
                  (T (setq oddllst (cons lin oddllst)))
                )
              )
              (progn
                (setq vtxlst (GetPolyVtx lindat))
                (setq j 0)
                (setq dat11 (nth j vtxlst))
                (repeat (1- (length vtxlst))
                  (setq j (1+ j))
                  (setq dat10 dat11)
                  (setq dat11 (nth j vtxlst))
                  (cond 
                    ((equal (car dat10) (car dat11) tol) (setq xlst (cons (car dat10) xlst)))
                    ((equal (cadr dat10) (cadr dat11) tol) (setq ylst (cons (cadr dat10) ylst)))
                    (T (setq oddllst (cons lin oddllst)))
                  )
                )
                (if (and (= 1 (cdr (assoc 70 lindat))) 
                         (not (BeSuitPnt (car vtxlst) (last vtxlst) tol))
                    )
                  (progn
                    (setq dat10 dat11)
                    (setq dat11 (car vtxlst))
                    (cond 
                      ((equal (car dat10) (car dat11) tol) (setq xlst (cons (car dat10) xlst)))
                      ((equal (cadr dat10) (cadr dat11) tol) (setq ylst (cons (cadr dat10) ylst)))
                      (T (setq oddllst (cons lin oddllst)))
                    )
                  )
                )
              )
            )
            (setq i (1+ i))
          )
          (if oddllst 
            (progn
              (setq i 0)
              (setq okoddllst nil)
              (repeat (length oddllst)
                (setq lin (nth i oddllst))
                (if (not (member lin okoddllst))
                  (setq okoddllst (cons lin okoddllst))
                )
                (setq i (1+ i))
              )
              (setq oddllst okoddllst)
              (setq i 0)
              (repeat (length oddllst)
                (setq lin (nth i oddllst))
                (redraw lin 3)
                (setq i (1+ i))
              )
              (alert "\n선분의 수직수평을 확인해주세요")
              (setq i 0)
              (repeat (length oddllst)
                (setq lin (nth i oddllst))
                (redraw lin 4)
                (setq i (1+ i))
              )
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
          
          (setq chkpntlst nil)
          (setq i 0)
          (setq nowx (nth i xlst))
          (repeat (1- (length xlst))
            (setq i (1+ i))
            (setq prvx nowx)
            (setq nowx (nth i xlst))
            (setq cenx (/ (+ prvx nowx) (float 2)))
            (setq j 0)
            (setq nowy (nth j ylst))
            (repeat (1- (length ylst))
              (setq j (1+ j))
              (setq prvy nowy)
              (setq nowy (nth j ylst))
              (setq ceny (/ (+ prvy nowy) (float 2)))
              (setq chkpntlst (cons (list cenx ceny) chkpntlst))
            )
          )
          (setq chkpntlst (reverse chkpntlst))
          (setvar "OSMODE" 0)
          (setvar "BLIPMODE" 0)
          (setvar "COPYMODE" 1)
          (setq blkpntlst nil)
          ;(setq i 0)
          ;(if hdObj
          ;  (repeat (sslength hdObj)
          ;    (setq hdname (ssname hdObj i))
          ;    (setq i (1+ i))
          ;    (vlax-put-property 
          ;      (vlax-ename->vla-object hdname) 
          ;      'Visible :vlax-false
          ;    )
          ;  )
          ;)
          (command "ISOLATEOBJECTS" linss "")
          (foreach yoso chkpntlst
            (setq bpresult (GetAreaCenter yoso nil))
            (if (not (cadr bpresult))
              (if (not (member (car bpresult) blppntlst))
                (setq blkpntlst (cons (car bpresult) blkpntlst))
              )
            )
          )
          (command "UNISOLATEOBJECTS")
          ;(setq i 0)
          ;(if hdObj
          ;  (repeat (sslength hdObj)
          ;    (setq hdname (ssname hdObj i))
          ;    (setq i (1+ i))
          ;    (vlax-put-property (vlax-ename->vla-object hdname) 'Visible :vlax-true)
          ;  )
          ;)
          (if blkpntlst
            (progn
              (foreach yoso blkpntlst
                (command "_COPY" blk "" (list 0 0) (list 0 0))
                (setq ent (entlast))
                (setq entdat (entget ent))
                (setq entdat (subst (cons 10 yoso) (cons 10 blkpnt) entdat))
                (entmod entdat)
                (ssadd ent BOAss)
              )
            )
          )
          (setvar "OSMODE" osm)
          (setvar "BLIPMODE" blm)
          (setvar "COPYMODE" cpm)
        )
        (progn
          (princ "\n\"LINE또는 LWPOLYLINE\"으로 된 객체들을 선택해주세요")
          (exit)
        )
      )
    ); kw가 "T"일 경우 progn종료
    (while (not flag)
      (setq ptmc nil)
      (cond
        ((= kw "B") 
         (progn
           (setq ptlu nil)
           (setq ptrd nil)
           (setq ptlu (getpoint "\n직사각형의 코너한곳을 선택해주시죠 :"))
           (if ptlu
             (setq ptrd (getcorner ptlu "\n나머지 한곳! :"))
           )
           (if (and ptlu ptrd) 
             (setq ptmc (list (/ (+ (car ptlu) (car ptrd)) 2) (/ (+ (cadr ptlu) (cadr ptrd)) 2)))   
             (setq flag T)
           )
         ))
        ((= kw "A") 
         (progn
           (setq hdObj (ssget "A" (list (cons 0 "text,mtext"))))
           (setvar "OSMODE" 0)
           (setvar "BLIPMODE" 0)
           (setq pnt (getpoint "\n영역내부 점을 선택해주세요 :"))
           (if pnt 
             (progn
               (setq mclist (GetAreaCenter pnt hdObj))
               (if (cadr mclist) 
                 (princ "\n영역확인 불가")
                 (setq ptmc (car mclist))
               )
             )
             (setq flag T)
           )
         ))
        ((= kw "V") 
         (progn
           (setq ptmc (getpoint "\n어느점에 맞춰드릴깝쇼? :"))
           (if (not ptmc) (setq flag T))
        ))
      )
      (if ptmc
        (progn
          (setvar "OSMODE" 0)
          (setvar "BLIPMODE" 0)
          (setvar "COPYMODE" 1)
          (command "_COPY" blk "" (list 0 0) (list 0 0))
          (setq ent (entlast))
          (setq entdat (entget ent))
          (setq entdat (subst (cons 10 ptmc) (cons 10 blkpnt) entdat))
          (entmod entdat)
          (ssadd ent BOAss)
        )
      )
      (setvar "OSMODE" osm)
      (setvar "BLIPMODE" blm)
      (setvar "COPYMODE" cpm)
    )
  )

  (if hlm (setvar 'HPISLANDDETECTIONMODE hlm))
  (if hld (setvar 'HPISLANDDETECTION hld))
  (if hbr (setvar 'HPBOUNDRETAIN hbr))
  (setq BOAss (cadr (sssetfirst nil BOAss)))
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ "\n따라단! 영역중앙 블록삽입 완료!")
  (princ)
); defun 종료
