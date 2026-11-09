;=====================================================
;  P23 폴리선종류변경
;  만든이 김호영 (@hogiyo95)

;  폴리선은 3D폴리선으로 바꿔주고, 
;  3D폴리선은 폴리선으로 바꿔줍니다.
;  3D폴리선 첫 정점의 Z값이
;  폴리선으로 변경 후의 고도가 됩니다.
;  2D폴리선은 3D폴리선으로 간주합니다.

;  제작: 2024.03.25
;=====================================================
;-----------------------------------------------------
; 함수설정
;-----------------------------------------------------
;   함수01. GetPolyVtx3D 폴리선의 3D정점리스트 획득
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
);함수01 defun 종료
;-----------------------------------------------------
;   함수02. POLY2Dto3D 폴리선을 3D폴리선으로 변경
(defun POLY2Dto3D (ent / EntCl VtxLst econs yoso
                   entdat dat8 dat62 dat6 dat48)

  (setq EntCl (Vlax-Curve-IsClosed ent))
  (setq VtxLst (GetPolyVtx3D ent))
 
  (setq entdat (entget ent))
  (setq dat8 (cdr (assoc 8 entdat)))
  (setq dat62 (assoc 62 entdat))
  (if dat62
    (setq dat62 (cdr dat62))
    (setq dat62 256)
  )
  (setq dat6 (assoc 6 entdat))
  (if dat6
    (setq dat6 (cdr dat6))
    (setq dat6 "BYLAYER")
  )
  (setq dat48 (assoc 48 entdat))
  (if dat48
    (setq dat48 (cdr dat48))
    (setq dat48 1.0)
  )
  
  (setq econs (list 
                (cons 0 "POLYLINE")
                (cons 100 "AcDbEntity")
                (cons 100 "AcDb3dPolyline")
                (cons 66 1)
                (cons 10 (list 0.0 0.0 0.0))
                (cons 8 dat8)
                (cons 62 dat62)
                (cons 6 dat6)
                (cons 48 dat48)
              )
  )
  (if EntCl
    (setq econs 
      (append econs (list (cons 70 9)))
    )
    (setq econs 
      (append econs (list (cons 70 8)))
    )
  )
  (entmake econs)
  (foreach yoso VtxLst
    (setq yoso (cons 10 yoso))
    (entmake (list 
               (cons 0 "VERTEX")
               (cons 70 32)
               yoso
             )
    )
  )
  (entmake (list (cons 0 "SEQEND")))
);함수02 defun 종료
;-----------------------------------------------------
;   함수03. POLY3Dto2D 3D폴리선을 폴리선으로 변경
(defun POLY3Dto2D (ent / EntCl zv VtxLst yoscon econs
                  entdat dat8 dat62 dat6 dat48)
  (setq EntCl (Vlax-Curve-IsClosed ent))
  (setq VtxLst (GetPolyVtx3D ent))
  (setq zv (caddr (car VtxLst)))

  (setq VtxLst (mapcar '(lambda (x) (list (car x) (cadr x))) VtxLst))
  
  (setq entdat (entget ent))
  (setq dat8 (cdr (assoc 8 entdat)))
  (setq dat62 (assoc 62 entdat))
  (if dat62
    (setq dat62 (cdr dat62))
    (setq dat62 256)
  )
  (setq dat6 (assoc 6 entdat))
  (if dat6
    (setq dat6 (cdr dat6))
    (setq dat6 "BYLAYER")
  )
  (setq dat48 (assoc 48 entdat))
  (if dat48
    (setq dat48 (cdr dat48))
    (setq dat48 1.0)
  )
  (setq econs (list 
                (cons 0 "LWPOLYLINE")
                (cons 100 "AcDbEntity")
                (cons 100 "AcDbPolyline")
                (cons 90 (length VtxLst))
                (cons 38 zv)
                (cons 8 dat8)
                (cons 62 dat62)
                (cons 6 dat6)
                (cons 48 dat48)
              )
  )
  (foreach yoso VtxLst
    (setq yoscon (cons 10 yoso))
    (setq econs (append econs (list yoscon)))
  )
  (if EntCl
    (setq econs 
      (append econs (list (cons 70 1)))
    )
    (setq econs 
      (append econs (list (cons 70 0)))
    )
  )
  (entmake econs)
);함수03 defun 종료

;-----------------------------------------------------
; 메인명령어설정
;-----------------------------------------------------
(defun c:P23 (/ cmd *error* orgss orglen i nowent nowdat kind 
              Pl2ss Pl3ss Pl2len Pl3len option kw P23ss)
  
  (princ "\n폴리선 또는 3D폴리선을 선택해주세요")
  (setq orgss (ssget))
  (setq cmd (getvar 'CMDECHO))
  (setvar 'CMDECHO 0)
  (command "UNDO" "BE")
  
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if Pl2ss
      (repeat (setq i (sslength Pl2ss))
        (vla-highlight (vlax-ename->vla-object (ssname Pl2ss (setq i (1- i)))) :vlax-false)
      )
    )
    (if Pl3ss
      (repeat (setq i (sslength Pl3ss))
        (vla-highlight (vlax-ename->vla-object (ssname Pl3ss (setq i (1- i)))) :vlax-false)
      )
    )
    (setvar 'CMDECHO 0)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (princ)
  )
  
  (setq orglen (sslength orgss))
  (setq Pl2ss (ssadd))
  (setq Pl3ss (ssadd))
  (setq i 0)
  (repeat orglen
    (setq nowent (ssname orgss i))
    (setq nowdat (entget nowent))
    (setq kind (cdr (assoc 0 nowdat)))
    (cond
      ((= kind "LWPOLYLINE") 
       (progn
         (vla-highlight (vlax-ename->vla-object nowent) :vlax-true)
         (ssadd nowent Pl2ss)
       ))
      ((= kind "POLYLINE") 
       (progn
         (vla-highlight (vlax-ename->vla-object nowent) :vlax-true)
         (ssadd nowent Pl3ss)
       ))
    )
    (setq i (1+ i))
  )
  (setq Pl2len (sslength Pl2ss))
  (setq Pl3len (sslength Pl3ss))
  (princ (strcat "\nPl2len은 " (itoa Pl2len) ", Pl3len은 " (itoa Pl3len)))
  (setq kw nil)
  (cond
    ((zerop Pl2len)
     (if (not (zerop Pl3len)) 
       (setq kw "3")
     ))
    ((zerop Pl3len)
     (if (not (zerop Pl2len)) 
       (setq kw "2")
     ))
    ((and (zerop Pl2len) (zerop Pl3len)) 
     (progn 
       (princ "\n작업할만한 객체가 없습니다.") 
       (exit)
     ))
    (T 
     (while (not kw)
       (setq option "\n둘 중에 무엇을 바꿀까요?[폴리선(2)/3D폴리선(3)] <2/3>:")
       (setq kw (getstring option))
       (if (not (or (= kw "2") (= kw "3")))
         (setq kw nil)
       )
     ))
  )
  
  (setq P23ss (ssadd))
  (cond
    ((= kw "2") 
     (progn
       (repeat (setq i Pl3len)
         (vla-highlight (vlax-ename->vla-object (ssname Pl3ss (setq i (1- i)))) :vlax-false)
       )
       (setq Pl3ss nil)
       (alert "현재 폴리선에 곡선이 있다면, 이를 펴겠습니다.\n되돌리려면 ctrl+z!")
       (setq i 0)
       (repeat Pl2len
         (setq nowent (ssname Pl2ss i))
         (POLY2Dto3D nowent)
         (ssadd (entlast) P23ss)
         (entdel nowent)
         (setq i (1+ i))
       )
     ))
    ((= kw "3") 
     (progn
       (repeat (setq i Pl2len)
         (vla-highlight (vlax-ename->vla-object (ssname Pl2ss (setq i (1- i)))) :vlax-false)
       )
       (setq Pl2ss nil)
       (alert "현재 3D폴리선의 올록볼록함을 잃게됩니다.\n되돌리려면 ctrl+z!")
       (setq i 0)
       (repeat Pl3len
         (setq nowent (ssname Pl3ss i))
         (POLY3Dto2D nowent)
         (ssadd (entlast) P23ss)
         (entdel nowent)
         (setq i (1+ i))
       )
     ))
    (T (princ "\n무언가 잘못되었다!"))
  )

  (setq P23ss (cadr (sssetfirst nil P23ss)))
  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)
  (if (= kw "2")
    (princ "\n두둥탁! 폴리선을 3D폴리선으로 바꾸어드렸습니다!")
    (princ "\n두둥탁! 3D폴리선을 폴리선으로 바꾸어드렸습니다!")
  )
  (princ)
);defun 종료