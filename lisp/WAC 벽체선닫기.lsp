;=====================================================
;  WAC 벽체선닫기
;  만든이 김호영 (@hogiyo95)

;  지정거리만큼 떨어져있는 선과 폴리선
;  사이가 열려있는 경우 선(LINE)을 생성합니다.
;  중첩반복문을 사용하므로, 
;  너무 많은 객체를 한번에 선택하면
;  시간이 오래 소요될 수 있습니다.

;  제작: 2024.11.25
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
;   함수02. GetPolyVtx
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
;   함수03. BeSuitPnt
(defun BeSuitPnt (pnt1 pnt2 tol)
  (< (sqrt (+ (expt (- (car pnt2) (car pnt1)) 2) 
              (expt (- (cadr pnt2) (cadr pnt1)) 2)
           )
     ) 
     tol
  )
);함수03 defun 종료
;-----------------------------------------------------
;   함수04. PonLCheckwithtol
(defun PonLCheckwithtol (Vtx p1 p2 tol / 
                        x0 y0 x1 y1 x2 y2 giulgi sangsu)
  (setq x0 (car Vtx))
  (setq y0 (cadr Vtx))
  (setq x1 (car p1))
  (setq y1 (cadr p1))
  (setq x2 (car p2))
  (setq y2 (cadr p2))
  (if (equal x1 x2 tol)
    (if (and (equal x0 x1 tol) (SaigapCheck y0 y1 y2)) T nil)
    (progn
      (setq giulgi (/ (- y2 y1) (float (- x2 x1))))
      (setq sangsu (- y1 (* giulgi x1)))
      (if (and (equal y0 (+ (* giulgi x0) sangsu) tol) (SaigapCheck x0 x1 x2)) T nil)
    )
  )
);함수04 defun 종료

;-----------------------------------------------------
; WAC 명령어설정
;-----------------------------------------------------
(defun c:WAC (/ *error* cmd osm blm lpr tol press i walss ent kind wallen wd WACss
              entdat ptlst1 ptlst2 len1 len2 pathlst pathlen j pntc rad pnt1 pnt2 
              path vtxlst flag dist)
  (setq press (ssget "I"))
  (setq cmd (getvar "CMDECHO"))
  (setq osm (getvar "OSMODE"))
  (setq blm (getvar "BLIPMODE"))
  (setq lpr (getvar "LUPREC"))
  (setq tol (/ (float 1) (expt 10 lpr)))
  (setvar "CMDECHO" 0)
  (command "UNDO" "BE")

  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar "OSMODE" osm)
    (setvar "BLIPMODE" blm)
    (if walss
      (repeat (setq i (sslength walss))
        (vla-highlight (vlax-ename->vla-object (ssname walss (setq i (1- i)))) :vlax-false)
      )
    )
    (setvar "CMDECHO" 0)
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ)
  )
  (setvar "OSMODE" 0)
  (setvar "BLIPMODE" 0)
  (if press
    (progn
      (setq i 0)
      (setq walss (ssadd))
      (repeat (sslength press)
        (setq ent (ssname press i))
        (setq kind (cdr (assoc 0 (entget ent))))
        (if (or (= kind "LWPOLYLINE") (= kind "LINE") (= kind "ARC"))
          (ssadd ent walss)
        )
        (setq i (1+ i))
      )
    )
  )
  (if (not walss)
    (setq walss (ssget (list (cons 0 "LINE,LWPOLYLINE,ARC"))))
  )
  (setq wallen (sslength walss))
  (repeat (setq i wallen)
    (vla-highlight (vlax-ename->vla-object (ssname walss (setq i (1- i)))) :vlax-true)
  )
  (setq wd nil)
  (if (not oldWAC) (setq oldWAC 200))
  (setq option (strcat "\n닫혀야할 이격거리 설정 <" (rtos oldWAC 2 2) ">:"))
  (setq wd (getreal option))
  (if (not wd) 
    (setq wd oldWAC)
    (setq oldWAC wd)
  )
  
  (setq WACss (ssadd))
  (setq ptlst1 nil)
  (setq pathlst nil)
  (setq i 0)
  (repeat wallen
    (setq ent (ssname walss i))
    (setq entdat (entget ent))
    (cond 
      ((= "LINE" (cdr (assoc 0 entdat))) 
       (progn
         (setq pnt1 (cdr (assoc 10 entdat)))
         (setq ptlst1 (cons (list (car pnt1) (cadr pnt1)) ptlst1))
         (setq pnt2 (cdr (assoc 11 entdat)))
         (setq ptlst1 (cons (list (car pnt2) (cadr pnt2)) ptlst1))
         (setq path (list (list (car pnt1) (cadr pnt1)) (list (car pnt2) (cadr pnt2))))
         (setq pathlst (cons path pathlst))
      ))
      ((= "LWPOLYLINE" (cdr (assoc 0 entdat))) 
       (if (= 0 (cdr (assoc 70 entdat)))
         (progn
           (setq vtxlst (GetPolyVtx entdat))
           (if (not (BeSuitPnt (car vtxlst) (last vtxlst) tol))
             (progn
               (setq ptlst1 (cons (car vtxlst) ptlst1))
               (setq ptlst1 (cons (last vtxlst) ptlst1))
             )
           )
           (setq j 0)
           (setq pnt2 (nth j vtxlst))
           (repeat (1- (length vtxlst))
             (setq j (1+ j))
             (setq pnt1 pnt2)
             (setq pnt2 (nth j vtxlst))
             (setq pathlst (cons (list pnt1 pnt2) pathlst))
           )
         )
         (progn
           (setq vtxlst (GetPolyVtx entdat))
           (setq vtxlst (cons (last vtxlst) vtxlst))
           (setq j 0)
           (setq pnt2 (nth j vtxlst))
           (repeat (1- (length vtxlst))
             (setq j (1+ j))
             (setq pnt1 pnt2)
             (setq pnt2 (nth j vtxlst))
             (setq pathlst (cons (list pnt1 pnt2) pathlst))
           )
         )
      ))
      ((= "ARC" (cdr (assoc 0 entdat))) 
       (progn
         (setq pntc (cdr (assoc 10 entdat)))
         (setq rad (cdr (assoc 40 entdat)))
         (setq pnt1 (polar pntc (cdr (assoc 50 entdat)) rad))
         (setq ptlst1 (cons (list (car pnt1) (cadr pnt1)) ptlst1))
         (setq pnt2 (polar pntc (cdr (assoc 51 entdat)) rad))
         (setq ptlst1 (cons (list (car pnt2) (cadr pnt2)) ptlst1))
         (setq path (list (list (car pnt1) (cadr pnt1)) (list (car pnt2) (cadr pnt2))))
         (setq pathlst (cons path pathlst))
      ))
    )
    (setq i (1+ i))
  )
  (setq len1 (length ptlst1))
  (setq pathlen (length pathlst))
  (setq ptlst2 nil)
  (setq i 0)
  (repeat len1
    (setq pnt1 (nth i ptlst1))
    (setq flag nil)
    (setq j 0)
    (while (and (not flag) (< j len1))
      (if (/= i j)
        (progn
          (setq pnt2 (nth j ptlst1))
          (if (BeSuitPnt pnt1 pnt2 tol)
            (setq flag T)
          )
        )
      )
      (setq j (1+ j))
    )
    (setq j 0)
    (while (and (not flag) (< j pathlen))
      (setq path (nth j pathlst))
      (if (PonLCheckwithtol pnt1 (car path) (cadr path) tol)
        (setq flag T)
      )
      (setq j (1+ j))
    )
    (if (not flag)
      (setq ptlst2 (cons pnt1 ptlst2))
    )
    (setq i (1+ i))
  )
  (setq len2 (length ptlst2))
  (setq i 0)
  (repeat len2
    (setq pnt1 (nth i ptlst2))
    (if pnt1
      (progn
        (setq j 0)
        (repeat len2
          (setq pnt2 (nth j ptlst2))
          (if pnt2
            (progn
              (setq dist (sqrt (+ (expt (- (car pnt2) (car pnt1)) 2) (expt (- (cadr pnt2) (cadr pnt1)) 2))))
              (if (equal dist wd tol)
                (progn
                  (entmake (list (cons 0 "LINE") (cons 10 pnt1) (cons 11 pnt2)))
                  (ssadd (entlast) WACss)
                  (setq ptlst2 (subst nil pnt1 ptlst2))
                  (setq ptlst2 (subst nil pnt2 ptlst2))
                )
              )
            )
          )
          (setq j (1+ j))
        )
      )
    )
    (setq i (1+ i))
  )
  
  (setvar "OSMODE" osm)
  (setvar "BLIPMODE" blm)
  (repeat (setq i wallen)
    (vla-highlight (vlax-ename->vla-object (ssname walss (setq i (1- i)))) :vlax-false)
  )
  (setq walss nil)
  (setq WACss (cadr (sssetfirst nil WACss)))
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ (strcat "\n따라단! " (rtos wd 2 2) "만큼 떨어진 벽체선 닫기완료!"))
  (princ)
); defun 종료
