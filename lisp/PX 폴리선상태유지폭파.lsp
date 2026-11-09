;=====================================================
;  PX 폴리선상태유지폭파
;  만든이 김호영 (@hogiyo95)

;  폴리선의 특성을 유지한 채, 
;  세그먼트별로 분리시킵니다.

;  제작: 2024.12.13
;=====================================================
;-----------------------------------------------------
; 함수설정
;-----------------------------------------------------
;   함수01. GetPolydata
(defun GetPolydata (EntLst num / datlst)
  (setq datlst nil)
  (foreach yoso EntLst
    (if (= (car yoso) num)
      (setq datlst (cons (cdr yoso) datlst))
    )
  )
  (reverse datlst)
);함수01 defun 종료

;-----------------------------------------------------
; PX 명령어설정
;-----------------------------------------------------
(defun c:PX (/ *error* cmd press i plss PXss ent pl pldat 
             pl06 pl08 pl38 pl43 pl62 pl70 pl90 pl10lst
             pl42lst j now10 prv10 now42 pl40lst pl41lst now40 now41)
  (setq cmd (getvar 'CMDECHO))
  (setq press (ssget "I"))
  (setvar 'CMDECHO 0)
  (command "UNDO" "BE")

  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if plss
      (repeat (setq i (sslength plss))
        (vla-highlight (vlax-ename->vla-object (ssname plss (setq i (1- i)))) :vlax-false)
      )
    )
    (setvar 'CMDECHO 0)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (princ)
  )

  (if press
    (progn
      (setq i 0)
      (setq plss (ssadd))
      (repeat (sslength press)
        (setq ent (ssname press i))
        (if (= "LWPOLYLINE" (cdr (assoc 0 (entget ent))))
          (ssadd ent plss)
        )
        (setq i (1+ i))
      )
    )
  )
  (if (not plss)
    (setq plss (ssget (list (cons 0 "LWPOLYLINE"))))
  )
  (setq PXss (ssadd))
  (setq i 0)
  (repeat (sslength plss)
    (setq pl (ssname plss i))
    (setq pldat (entget pl))
    (setq pl06 (cdr (assoc 6 pldat)))
    (if (not pl06) (setq pl06 "BYLAYER"))
    (setq pl08 (cdr (assoc 8 pldat)))
    (setq pl38 (cdr (assoc 38 pldat)))
    (setq pl62 (cdr (assoc 62 pldat)))
    (if (not pl62) (setq pl62 256))
    (setq pl70 (cdr (assoc 70 pldat)))
    (setq pl90 (cdr (assoc 90 pldat)))
    (setq pl10lst (GetPolydata pldat 10))
    (if (= pl70 1)
      (setq pl10lst (append pl10lst (list (car pl10lst))))
      (setq pl90 (1- pl90))
    )
    (setq pl42lst (GetPolydata pldat 42))
    (setq pl43 (cdr (assoc 43 pldat)))
    (if pl43
      (progn
        (setq j 0)
        (setq now10 (nth j pl10lst))
        (repeat pl90
          (setq now42 (nth j pl42lst))
          (setq j (1+ j))
          (setq prv10 now10)
          (setq now10 (nth j pl10lst))
          (entmake (list (cons 0 "LWPOLYLINE") 
                         (cons 100 "AcDbEntity")
                         (cons 100 "AcDbPolyline")
                         (cons 6 pl06)
                         (cons 8 pl08)
                         (cons 38 pl38)
                         (cons 43 pl43)
                         (cons 62 pl62)
                         (cons 70 0)
                         (cons 90 2)
                         (cons 10 prv10)
                         (cons 42 now42)
                         (cons 10 now10)
                   )
          )
          (ssadd (entlast) PXss)
        )
      )
      (progn
        (setq pl40lst (GetPolydata pldat 40))
        (setq pl41lst (GetPolydata pldat 41))
        (setq j 0)
        (setq now10 (nth j pl10lst))
        (repeat pl90
          (setq now40 (nth j pl40lst))
          (setq now41 (nth j pl41lst))
          (setq now42 (nth j pl42lst))
          (setq j (1+ j))
          (setq prv10 now10)
          (setq now10 (nth j pl10lst))
          (entmake (list (cons 0 "LWPOLYLINE") 
                         (cons 100 "AcDbEntity")
                         (cons 100 "AcDbPolyline")
                         (cons 6 pl06)
                         (cons 8 pl08)
                         (cons 38 pl38)
                         (cons 62 pl62)
                         (cons 70 0)
                         (cons 90 2)
                         (cons 10 prv10)
                         (cons 40 now40)
                         (cons 41 now41)
                         (cons 42 now42)
                         (cons 10 now10)
                   )
          )
          (ssadd (entlast) PXss)
        )
      )
    )

    (setq i (1+ i))
  )
  (command "_ERASE" plss "")
  (setq plss nil)
  (sssetfirst nil PXss)
  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)
  (princ "\n따라단! 폴리선 형상대로 폭파완료!")
  (princ)
); defun 종료
