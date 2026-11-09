;=====================================================
;  ESR 입단면도광선발사
;  만든이 김호영 (@hogiyo95)

;  Elevation&Section Ray
;  광선은 모두 아래방향으로 발사됩니다.
;  폴리선 하부정점 및 교차점에서 광선발사 
;  폴리라인 및 라인을 선택하면, 모든 하부정점과 교차점에서
;  "esr입단면광선"레이어의 객체로 광선이 작성됩니다.
;  해당레이어는 색상 7, 선종류 Continuous, 투명도 30입니다.

;  제작: 2024.02.23
;=====================================================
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
;   함수03. DownPntP 폴리라인 하부정점만 획득
(defun DownPntP (pnt vtxlst minX maxX /
                x0 y0 x1 y1 x2 y2 
                flag giulgi sangsu yp)
  (setq x0 (car pnt))
  (setq y0 (cadr pnt))
  (setq x2 (car (car vtxlst)))
  (setq y2 (cadr (car vtxlst)))
  (if (= x2 x0)
    (if (< y2 y0) (setq flag nil))
  )
  (if (or (< x0 minX) (> x0 maxX))
    (setq flag nil)
    (setq flag T)
  )
  (setq i 1)
  (while (and flag (< i (length vtxlst)))
    (setq x1 x2)
    (setq y1 y2)
    (setq x2 (car (nth i vtxlst)))
    (setq y2 (cadr (nth i vtxlst)))
    (if (= x2 x0)
      (if (< y2 y0) (setq flag nil))
      (if (SaigapCheck x0 x1 x2)
        (progn
          (setq giulgi (/ (- y2 y1) (- x2 x1)))
          (setq sangsu (- y1 (* giulgi x1)))
          (setq yp (+ (* giulgi x0) sangsu))
          (if (< yp y0) (setq flag nil))
        )
      )
    )
    (setq i (1+ i))
  )
  flag
);함수03 defun 종료
;-----------------------------------------------------
;   함수04. BeSuitPnt 비슷하거나 같은 위치의 점인지 판단
(defun BeSuitPnt (pnt1 pnt2 tol)
  (< (sqrt (+ (expt (- (car pnt2) (car pnt1)) 2) 
              (expt (- (cadr pnt2) (cadr pnt1)) 2)
           )
     ) 
     tol
  )
);함수04 defun 종료
;-----------------------------------------------------
;   함수05. lib:IsPtInView 주어진 점이 현재 화면에 보이는지 판단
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
);함수05 defun 종료
;-----------------------------------------------------
;   함수06. lib:pt_extents 최소최대 XYZ 좌표를 계산하여 객체의 경계정의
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
);함수06 defun 종료
;-----------------------------------------------------
;   함수07. lib:Zoom2Lst 주어진 점 리스트를 포함하는 영역으로 화면을 줌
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
);함수07 defun 종료
;-----------------------------------------------------
;   함수08. GetXrefName 파일 안의 XREF요소 이름 리스트 반환
(defun GetXrefName (/ doc theblocks theList yesxref ablock)
  (vl-load-com)
  (setq doc (vla-get-activedocument (vlax-get-Acad-Object)))
  (setq theblocks (vla-get-blocks doc))

  (setq theList '())
  (vlax-for item theblocks
    (setq yesxref (vlax-get-property item 'isXref))
    (if (= yesxref :vlax-true)
      (progn
        (setq ablock (vlax-get-property item 'Name))
        (setq theList (append (list ablock) theList))
      );progn
    );if
  );vlax-for
  theList
);함수08 defun 종료
;-----------------------------------------------------
;   함수09. LM:burstobject:IBK 중첩블록객체폭파
(defun LM:burstobject:IBK ( obj nst / col ent err lay lin lst tmp )
  (if
    (and
      (= "AcDbBlockReference" (vla-get-objectname obj))
      (not (vlax-property-available-p obj 'path))
      (vlax-write-enabled-p  obj)
      (or (and (LM:usblock-p obj)
               (not (vl-catch-all-error-p (setq err (vl-catch-all-apply 'vlax-invoke (list obj 'explode)))))
               (setq lst err)
          )
        (progn
          (setq tmp (vla-copy obj))
          (setq ent (LM:entlast))
          (setvar 'qaflags 0)
          (vl-cmdf "_.explode" (vlax-vla-object->ename tmp))
          (while (setq ent (entnext ent))
            (setq lst (cons (vlax-ename->vla-object ent) lst))
          )
          lst
        )
      )
    )
    (progn
      (foreach att (vlax-invoke obj 'getattributes)
        (if
          (and
            (= :vlax-false (vla-get-invisible att))
            (= :vlax-true  (vla-get-visible   att))
          )
          (  (if (and (vlax-property-available-p att 'mtextattribute) (= :vlax-true (vla-get-mtextattribute att)))
                LM:burst:matt2mtext 
                LM:burst:att2text
             )
            (entget (vlax-vla-object->ename att))
          )
        )
      )
      (foreach new lst
        (cond
          ((not (vlax-write-enabled-p new)))
          ((= :vlax-false (vla-get-visible new)) (vla-delete new))
          ((= "HATCH" (cdr (assoc 0 (entget (vlax-vla-object->ename new))))) (vla-delete new))
          (T
            (if (= "AcDbAttributeDefinition" (vla-get-objectname new))
              (progn
                (if
                  (and
                    (= :vlax-true  (vla-get-constant  new))
                    (= :vlax-false (vla-get-invisible new))
                  )
                  ( (if (and (vlax-property-available-p new 'mtextattribute) (= :vlax-true (vla-get-mtextattribute new)))
                      LM:burst:matt2mtext 
                      LM:burst:att2text
                  )
                  (entget (vlax-vla-object->ename new))
                  )
                )
                (vla-delete new)
              )
              (if nst (LM:burstobject:IBK new nst))
            )
          )
        )
      )
      (vla-delete obj)
    )
  )
);함수09 defun 종료
;-----------------------------------------------------
;   함수10. LM:burst:removepairs
(defun LM:burst:removepairs ( itm lst )
    (vl-remove-if '(lambda ( x ) (member (car x) itm)) lst)
);함수10 defun 종료
;-----------------------------------------------------
;   함수11. LM:burst:remove1stpairs
(defun LM:burst:remove1stpairs (itm lst)
    (vl-remove-if '(lambda ( x ) (if (member (car x) itm) (progn (setq itm (vl-remove (car x) itm)) t))) lst)
);함수11 defun 종료
;-----------------------------------------------------
;   함수12. LM:burst:remove1stpairs
(defun LM:burst:att2text (enx)
    (entmakex
        (append '((0 . "TEXT"))
            (LM:burst:removepairs '(000 002 003 070 074 100 280 440)
                (subst (cons 73 (cdr (assoc 74 enx))) (assoc 74 enx) enx)
            )
        )
    )
);함수12 defun 종료
;-----------------------------------------------------
;   함수13. LM:burst:matt2mtext
(defun LM:burst:matt2mtext (enx)
    (entmakex
        (append '((0 . "MTEXT") (100 . "AcDbEntity") (100 . "AcDbMText"))
            (LM:burst:remove1stpairs
                (if (= "ATTDEF" (cdr (assoc 0 enx)))
                   '(001 003 007 010 040 041 050 071 072 073 210)
                   '(001 007 010 040 041 050 071 072 073 210)
                )
                (LM:burst:removepairs '(000 002 011 042 043 051 070 074 100 101 102 280 330 360 440) enx)
            )
            (list (assoc 011 (reverse enx)))
        )
    )
);함수13 defun 종료
;-----------------------------------------------------
;   함수14. LM:usblock-p
(defun LM:usblock-p (obj / s)
    (if (vlax-property-available-p obj 'xeffectivescalefactor)
        (setq s "effectivescalefactor")
        (setq s "scalefactor")
    )
    (eval
        (list 'defun 'LM:usblock-p '( obj )
            (list 'and
                (list 'equal
                    (list 'abs (list 'vlax-get-property 'obj (strcat "x" s)))
                    (list 'abs (list 'vlax-get-property 'obj (strcat "y" s)))
                    1e-8
                )
                (list 'equal
                    (list 'abs (list 'vlax-get-property 'obj (strcat "x" s)))
                    (list 'abs (list 'vlax-get-property 'obj (strcat "z" s)))
                    1e-8
                )
            )
        )
    )
    (LM:usblock-p obj)
);함수14 defun 종료
;-----------------------------------------------------
;   함수15. LM:entlast
(defun LM:entlast (/ ent tmp)
    (setq ent (entlast))
    (while (setq tmp (entnext ent)) (setq ent tmp))
    ent
);함수15 defun 종료
;-----------------------------------------------------
;   함수16. TransVtxlst
(defun TransVtxlst (vtxlst j k / i vtx translst)
  (setq i 0)
  (setq translst nil)
  (repeat (length vtxlst)
    (setq vtx (nth i vtxlst))
    (setq translst (cons (trans vtx j k) translst))
    (setq i (1+ i))
  )
  (reverse translst)
);함수16 defun 종료
;-----------------------------------------------------
; 메인명령어설정
;-----------------------------------------------------
(defun c:ESR(/ *error* cmd osm blm lpr tol cpm qaf eslin lindat kind vtxlst linclp linhand raylst 
             xreflst preintpss intpss i delentlst ent entdat entl obj ObjLst vlaeslin Intpnt pnt 
             oklst flag dnvlst xlst minX maxX ESRss vlaLAY chkLAY LAYnm lockedlaylst translst zpt zh zch)
  (princ "\n입단면도 작성을 위한 광선발사 명령접수!")
  (setq cmd (getvar "CMDECHO"))
  (setq osm (getvar "OSMODE"))
  (setq blm (getvar "BLIPMODE"))
  (setq lpr (getvar "LUPREC"))
  (setq tol (/ (float 1) (expt 10 lpr)))
  (setq cpm (getvar "COPYMODE"))
  (setq qaf (getvar "QAFLAGS"))
  (setq zpt nil)
  (setq zh nil)
  (setq zch nil)
  
  (setvar "CMDECHO" 0)
  (command "undo" "be")
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar "COPYMODE" cpm)
    (setvar "OSMODE" osm)
    (setvar "BLIPMODE" blm)
    (setvar "QAFLAGS" qaf)
    (if eslin (redraw eslin 4))
    (setq vlaLAY (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))))
    (if lockedlaylst
      (foreach yoso lockedlaylst
        (vla-put-lock (vla-item vlaLAY yoso) :vlax-true)
      )
    )
    (if zch 
      (command-s "_.ZOOM" "C" zpt zh)
    )
    (command-s "undo" "e")
    (setvar "CMDECHO" cmd)
    (princ)
  )
  
  (vl-load-com)
; 폴리선 선택 후 정점획득
  (setq eslin nil)
  (while (not eslin)
    (setq eslin (car (entsel "\n하부정점 및 교차점에서 광선을 쏠 선을 선택:")))
    (if eslin
      (progn
        (setq lindat (entget eslin))
        (setq kind (cdr (assoc 0 lindat)))
        (cond
          ((= kind "LWPOLYLINE") 
           (progn
             (setq vtxlst (GetPolyVtx lindat))
             (if (not (BeSuitPnt (car vtxlst) (last vtxlst) tol))
               (if (zerop (cdr (assoc 70 lindat)))
                 (setq linclp nil)
                 (progn
                   (setq vtxlst (append vtxlst (list (car vtxlst))))
                   (setq linclp T)
                 )
               )
               (setq linclp T)
             )
             (setq linhand (cdr (assoc 5 lindat)))
          ))
          ((= kind "LINE") 
           (progn
             (setq vtxlst (list (cdr (assoc 10 lindat)) (cdr (assoc 11 lindat))))
             (setq vtxlst (mapcar '(lambda (x) (list (car x) (cadr x))) vtxlst))
             (setq linclp nil)
             (setq linhand (cdr (assoc 5 lindat)))
          ))
          ((= kind "POLYLINE") 
           (progn
             (princ "\n경량폴리선으로 바꿔주세요")
             (setq eslin nil)
          ))
          (T 
           (progn
             (princ "\n선 또는 폴리선이 아닙니다")
             (setq eslin nil)
          ))
        )
      )
    )
  )
  (redraw eslin 3)
  
; 폴리선에 닿는 모든객체 확보
  
  (setq raylst vtxlst)
  (setq translst (TransVtxlst vtxlst 0 1))
  (setq zpt (getvar "VIEWCTR"))
  (setq zh (getvar "VIEWSIZE"))
  (setq zch (lib:Zoom2Lst translst))
  (if linclp
    (setq preintpss (ssget "CP" translst))
    (setq preintpss (ssget "F" translst))
  )

  (if preintpss
    (progn
      (setq lockedlaylst nil)
      (setq vlaLAY (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))))
      (setq chkLAY (tblnext "LAYER" T))
      (while chkLAY
        (setq LAYnm (cdr (assoc 2 chkLAY)))
        (if (= (vla-get-lock (vla-item vlaLAY LAYnm)) :vlax-true)
          (progn
            (setq lockedlaylst (cons LAYnm lockedlaylst))
            (vla-put-lock (vla-item vlaLAY LAYnm) :vlax-false)
          )
        )
        (setq chkLAY (tblnext "LAYER")) 
      )
      (setq xreflst (GetXrefName))
      (setvar "OSMODE" 0)
      (setvar "BLIPMODE" 0)
      (setvar "COPYMODE" 1)
      (setq i 0)
      (setq delentlst nil)
      (setq intpss (ssadd))
      (repeat (sslength preintpss)
        (setq ent (ssname preintpss i))
        (setq entdat (entget ent))
        (if (/= (cdr (assoc 5 entdat)) linhand)
          (if (= (cdr (assoc 0 entdat)) "INSERT")
            (if (not (member (cdr (assoc 2 entdat)) xreflst))
              (progn
                (setq entl (entlast))
                (command "_COPY" ent "" (list 0 0) (list 0 0))
                (setq obj (vlax-ename->vla-object (entlast)))
                (LM:burstobject:IBK obj T)
                (setvar "QAFLAGS" qaf)
                (setq entl (entnext entl))
                (while entl
                  (setq delentlst (cons entl delentlst))
                  (ssadd entl intpss)
                  (setq entl (entnext entl))
                )
              )
            )
            (ssadd ent intpss)
          )
        )
        (setq i (1+ i))
      )
      (setq ObjLst (mapcar 'vlax-ename->vla-object (vl-remove-if 'listp (mapcar 'cadr (ssnamex intpss)))))
      (setq vlaeslin (vlax-ename->vla-object eslin))
      (foreach yoso ObjLst
        (setq i 0)
        (if (setq Intpnt (vlax-invoke vlaeslin 'intersectwith yoso acextendnone))
          (if (= (length Intpnt) 3)
            (setq raylst (append raylst (list (list (car Intpnt) (cadr Intpnt)))))
            (repeat (/ (length Intpnt) 3)
              (setq pnt (list (nth i Intpnt) (nth (1+ i) Intpnt)))
              (setq raylst (append raylst (list pnt)))
              (setq i (+ i 3))
            )
          )
        )
      )
    )
    (progn
      (princ "\n교차점이 없습니다.")
      (exit)
    )
  )

  (if delentlst
    (foreach yoso delentlst
      (entdel yoso)
    )
  )
  (setq vlaLAY (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))))
  (if lockedlaylst
    (foreach yoso lockedlaylst
      (vla-put-lock (vla-item vlaLAY yoso) :vlax-true)
    )
  )
  (setq lockedlaylst nil)

  ; 중복점제거
  (setq oklst nil)
  (setq i 0)
  (repeat (length raylst)
    (setq pnt (nth i raylst))
    (setq flag nil)
    (if oklst
      (progn
        (foreach yoso oklst
          (if (BeSuitPnt pnt yoso tol)
            (setq flag T)
          )
        )
        (if (not flag)
          (setq oklst (cons pnt oklst))
        )
      )
      (setq oklst (cons pnt oklst))
    )
    (setq i (1+ i))
  )
  (setq raylst (reverse oklst))
  
; 폴리선의 하부정점리스트 획득
  (setq dnvlst nil)
  (setq xlst (mapcar 'car vtxlst))
  (setq minX (apply 'min xlst))
  (setq maxX (apply 'max xlst))
  (foreach yoso raylst
    (if (DownPntP yoso vtxlst minX maxX)
      (setq dnvlst (append dnvlst (list yoso)))
    )
  )
  
; 중복선제거
  (setq raylst nil)
  (setq i 0)
  (repeat (length dnvlst)
    (setq pnt (nth i dnvlst))
    (if raylst
      (if (not (member (car pnt) (mapcar 'car raylst)))
        (setq raylst (append raylst (list pnt)))
      )
     (setq raylst (append raylst (list pnt)))
    )
    (setq i (1+ i))
  )
  
; 광선레이어 확보
  (if (not (tblsearch "layer" "esr입단면광선"))
    (progn
      (vla-add (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))) "esr입단면광선")
      (command "-LAYER" "C" "7" "esr입단면광선" "TR" "30" "esr입단면광선" "L" "CONTINUOUS" "esr입단면광선" "")
    )
  )

; 광선발사
  (setq ESRss (ssadd))
  (foreach yoso raylst
    (entmake (list 
               (cons 0 "RAY")
               (cons 100 "AcDbEntity")
               (cons 100 "AcDbRay")
               (cons 8 "esr입단면광선")
               (cons 10 (list (car yoso) (cadr yoso) 0))
               (cons 11 (list 0 -1 0))
             )
    )
    (ssadd (entlast) ESRss)
  )
  
  (if (/= (cdr (assoc 8 (entget (entlast)))) "esr입단면광선")
    (command "CHANGE" ESRss "" "P" "LA" "esr입단면광선" "" "")
  )
  (if zch 
    (command "_.ZOOM" "C" zpt zh)
  )
  (setvar "OSMODE" osm)
  (setvar "BLIPMODE" blm)
  (setvar "COPYMODE" cpm)
  (setvar "QAFLAGS" qaf)
  (redraw eslin 4)
  (setq ESRss (cadr (sssetfirst nil ESRss)))
  (command "undo" "e")
  (setvar "CMDECHO" cmd)
  (princ (strcat "\n폴리선 하부정점 및 교차점에서 광선 " (itoa (length raylst)) "개 발사완료"))
  (princ)
); defun 종료