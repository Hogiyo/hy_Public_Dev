;=====================================================
;  NXB 가까운엑스라인교차점에블록옮기기
;  만든이 김호영 (@hogiyo95)

;  가장 가까운 엑스라인 교차점으로
;  선택한 블록이 옮겨집니다.

;  제작: 2024.11.22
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
;   함수04. GetNearPntfromList
(defun GetNearPntfromList (pnt ptlst / i npt sdist dist cpt)
  (setq i 0)
  (setq sdist 1e308)
  (setq npt nil)
  (repeat (length ptlst)
    (setq cpt (nth i ptlst))
    (setq dist (sqrt (+ (expt (- (car cpt) (car pnt)) 2) (expt (- (cadr cpt) (cadr pnt)) 2))))
    (if (> sdist dist)
      (progn
        (setq sdist dist)
        (setq npt cpt)
      )
    )
    (setq i (1+ i))
  )
  npt
);함수04 defun 종료

;-----------------------------------------------------
; 메인명령어설정
;-----------------------------------------------------
(defun c:NXB(/ *error* cmd osm blm lpr tol xlss objlst bplst i j vlabplin Intpnt 
            pnt oklst flag NXBss blk option kw npt)
  (princ "\n가까운 엑스라인교차점에 블록옮기기 명령접수!")
  (setq cmd (getvar "CMDECHO"))
  (setq osm (getvar "OSMODE"))
  (setq blm (getvar "BLIPMODE"))
  (setq lpr (getvar "LUPREC"))
  (setq tol (/ (float 1) (expt 10 lpr)))
  
  (setvar "CMDECHO" 0)
  (command "undo" "be")
  
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar "OSMODE" osm)
    (setvar "BLIPMODE" blm)
    (if blk
      (redraw blk 4)
    )
    (if xlss
      (progn
        (setq i 0)
        (repeat (sslength xlss)
          (redraw (ssname xlss i) 4)
          (setq i (1+ i))
        )
      )
    )
    (command-s "undo" "e")
    (setvar "CMDECHO" cmd)
    (princ)
  )
  
  (vl-load-com)

  (setq xlss (ssget "A" (list (cons 0 "XLINE"))))
  (setq i 0)
  (repeat (sslength xlss)
    (redraw (ssname xlss i) 3)
    (setq i (1+ i))
  )
  (if xlss
    (progn
      (setq objlst (mapcar 'vlax-ename->vla-object (vl-remove-if 'listp (mapcar 'cadr (ssnamex xlss)))))
      (setq bplst '())
      (setq i 0)
      (repeat (length objlst)
        (setq vlabplin (nth i objlst))
        (foreach yoso objlst
          (setq j 0)
          (if (setq Intpnt (vlax-invoke vlabplin 'intersectwith yoso acextendnone))
            (if (= (length Intpnt) 3)
              (setq bplst (append bplst (list (list (car Intpnt) (cadr Intpnt)))))
              (repeat (/ (length Intpnt) 3)
                (setq pnt (list (nth j Intpnt) (nth (1+ j) Intpnt)))
                (setq bplst (append bplst (list pnt)))
                (setq j (+ j 3))
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
    (princ "\n띠딕! XLINE객체가 없습니다!")
  )
  
  (if (> (length bplst) 0) 
    (progn
      (setq oklst nil)
      (setq i 0)
      (repeat (length bplst)
        (setq pnt (nth i bplst))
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
      (setq bplst (reverse oklst))
    )
    (princ "\n띠딕! XLINE간의 교차점이 없습니다!")
  )
  (princ (itoa (length bplst)))
  
  ; 배치할 블록 선택
  (setq NXBss (ssadd))
  (setq blk (car (entsel "\n배치할 블록선택")))
  (while blk
    (setq blkdat (entget blk))
    (if (= (cdr (assoc 0 blkdat)) "INSERT")
      (setq blkpnt (cdr (assoc 10 blkdat)))
      (progn
        (redraw blk 3)
        (setq option "\n선택한 객체는 블록이 아닙니다. 그래도 ㄱ? [예(Y)/아니오(N)] <N>:")
        (setq kw (strcase (getstring option)))
        (if (= kw "Y")
          (setq blkpnt (cdr (assoc 10 blkdat)))
          (setq blk nil)
        )
        (redraw blk 4)
      )
    )
    (if blk
      (progn
        (ssadd blk NXBss)
        (setq npt (GetNearPntfromList blkpnt bplst))
        (command "_MOVE" blk "" (trans blkpnt 0 1) (trans npt 0 1))
      )
    )
    (setq blk (car (entsel "\n배치할 블록선택")))
  )
  (setq i 0)
  (repeat (sslength xlss)
    (redraw (ssname xlss i) 4)
    (setq i (1+ i))
  )
  (setvar "OSMODE" osm)
  (setvar "BLIPMODE" blm)
  (setq NXBss (cadr (sssetfirst nil NXBss)))
  (command "undo" "e")
  (setvar "CMDECHO" cmd)
  (princ)
); defun 종료