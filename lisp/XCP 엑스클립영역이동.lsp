;=====================================================
;  XCP 엑스클립영역이동
;  만든이 김호영 (@hogiyo95)

;  엑스클립의 위치는 그대로 두고
;  잘린 영역만 이동합니다.

;  제작: 2025.01.09
;=====================================================
;-----------------------------------------------------
; 함수설정
;-----------------------------------------------------
;   함수01. GetPolyVtx
(defun GetPolyVtx (EntLst / VLst)
  (setq VLst nil)
  (foreach yoso EntLst
    (if (= (car yoso) 10)
      (setq VLst (cons (cdr yoso) VLst))
    )
  )
  (reverse VLst)
);함수01 defun 종료
;-----------------------------------------------------
;   함수02. hy_Rectanglep
(defun hy_Rectanglep (vtxlst dat70 / xlst ylst flag i prvx prvy nowx nowy)
  (if (zerop dat70)
    (progn
      (if (and (= (car vtxlst) (last vtxlst)) (= 5 (length vtxlst)))
        (progn
          (setq vtxlst (cdr vtxlst))
          (setq xlst (mapcar 'car vtxlst))
          (setq ylst (mapcar 'cadr vtxlst))
          (setq flag T)
          (setq i 0)
          (setq prvx (last xlst))
          (setq prvy (last ylst))
          (setq nowx (nth i xlst))
          (setq nowy (nth i ylst))
          (cond
            ((= prvx nowx) 
             (repeat 3
               (setq i (1+ i))
               (setq prvx nowx)
               (setq prvy nowy)
               (setq nowx (nth i xlst))
               (setq nowy (nth i ylst))
               (if (zerop (rem i 2)) 
                 (if (/= prvx nowx) (setq flag nil))
                 (if (/= prvy nowy) (setq flag nil))
               )
            ))
            ((= prvy nowy) 
             (repeat 3
               (setq i (1+ i))
               (setq prvx nowx)
               (setq prvy nowy)
               (setq nowx (nth i xlst))
               (setq nowy (nth i ylst))
               (if (zerop (rem i 2)) 
                 (if (/= prvy nowy) (setq flag nil))
                 (if (/= prvx nowx) (setq flag nil))
               )
            ))
            (T (setq flag nil))
          )
          (if flag 
            (list (list (apply 'min xlst) (apply 'max ylst))
                  (list (apply 'max xlst) (apply 'min ylst))
            )
            nil
          )
        )
        nil
      )
    )
    (progn 
      (if (= (car vtxlst) (last vtxlst))
        (setq vtxlst (cdr vtxlst))
      )
      (if (= 4 (length vtxlst))
        (progn
          (setq xlst (mapcar 'car vtxlst))
          (setq ylst (mapcar 'cadr vtxlst))
          (setq flag T)
          (setq i 0)
          (setq prvx (last xlst))
          (setq prvy (last ylst))
          (setq nowx (nth i xlst))
          (setq nowy (nth i ylst))
          (cond
            ((= prvx nowx) 
             (repeat 3
               (setq i (1+ i))
               (setq prvx nowx)
               (setq prvy nowy)
               (setq nowx (nth i xlst))
               (setq nowy (nth i ylst))
               (if (zerop (rem i 2)) 
                 (if (/= prvx nowx) (setq flag nil))
                 (if (/= prvy nowy) (setq flag nil))
               )
            ))
            ((= prvy nowy) 
             (repeat 3
               (setq i (1+ i))
               (setq prvx nowx)
               (setq prvy nowy)
               (setq nowx (nth i xlst))
               (setq nowy (nth i ylst))
               (if (zerop (rem i 2)) 
                 (if (/= prvy nowy) (setq flag nil))
                 (if (/= prvx nowx) (setq flag nil))
               )
            ))
            (T (setq flag nil))
          )
          (if flag 
            (list (list (apply 'min xlst) (apply 'max ylst))
                  (list (apply 'max xlst) (apply 'min ylst))
            )
            nil
          )
        )
        nil
      )
    )
  )
);함수02 defun 종료
;-----------------------------------------------------
; XCP 명령어설정
;-----------------------------------------------------
(defun c:XCP (/ *error* cmd cpm press i xcss delss ent entdat kind 
              pnt1 pnt2 dx dy xc xcpl pldat vtxlst recp pntlu pntrd)
  (setq press (ssget "I"))
  (setq cmd (getvar "CMDECHO"))
  (setq delss (ssadd))
  (setvar "CMDECHO" 0)
  (command "UNDO" "BE")

  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if xcss
      (repeat (setq i (sslength xcss))
        (vla-highlight (vlax-ename->vla-object (ssname xcss (setq i (1- i)))) :vlax-false)
      )
    )
    (if delss 
      (command "_.ERASE" delss "")
    )
    (setvar "CMDECHO" 0)
    (setvar "COPYMODE" cpm)
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ)
  )

  (if press
    (progn
      (setq i 0)
      (setq xcss (ssadd))
      (repeat (sslength press)
        (setq ent (ssname press i))
        (setq entdat (entget ent))
        (setq kind (cdr (assoc 0 entdat)))
        (if (and (= kind "INSERT") (assoc 360 entdat))
          (ssadd ent xcss)
        )
        (setq i (1+ i))
      )
    )
  )
  (while (not xcss)
    (setq press (ssget (list (cons 0 "INSERT"))))
    (setq i 0)
    (setq xcss (ssadd))
    (repeat (sslength press)
      (setq ent (ssname press i))
      (setq entdat (entget ent))
      (setq kind (cdr (assoc 0 entdat)))
      (if (and (= kind "INSERT") (assoc 360 entdat))
        (ssadd ent xcss)
      )
      (setq i (1+ i))
    )
  )
  (repeat (setq i (sslength xcss))
    (vla-highlight (vlax-ename->vla-object (ssname xcss (setq i (1- i)))) :vlax-true)
  )
  (setq pnt1 nil)
  (while (not pnt1)
    (setq pnt1 (getpoint "\n기준점 지정"))
  )
  (setq pnt2 nil)
  (while (not pnt2)
    (setq pnt2 (getpoint pnt1 "\n이동할 지점"))
  )
  (setq dx (- (car pnt2) (car pnt1)))
  (setq dy (- (cadr pnt2) (cadr pnt2)))
  
  (setq i 0)
  (repeat (sslength xcss)
    (setq xc (ssname xcss i))
    (command "_.XCLIP" xc "" "P")
    (setq xcpl (entlast))
    (setq pldat (entget xcpl))
    (setq vtxlst (GetPolyVtx pldat))
    (setq recp (hy_Rectanglep vtxlst (cdr (assoc 70 pldat))))
    (if recp
      (progn
        (setq pntlu (car recp))
        (setq pntrd (cadr recp))
        (command "_.XCLIP" xc "" "N" "Y" "R" 
                 (list (- (car pntlu) dx) (- (cadr pntlu) dy)) 
                 (list (- (car pntrd) dx) (- (cadr pntrd) dy))
        )
        (command "_.MOVE" xc "" (list 0 0) (list dx dy))
      )
      (progn
        (command "_.MOVE" xcpl "" (list dx dy) (list 0 0))
        (command "_.XCLIP" xc "" "N" "Y" "S" xcpl)
        (command "_.MOVE" xc "" (list 0 0) (list dx dy))
      )
    )
    (ssadd xcpl delss)
    (setq i (1+ i))
  )
  (command "_.ERASE" delss "")
  (setq delss nil)
  
  (repeat (setq i (sslength xcss))
    (vla-highlight (vlax-ename->vla-object (ssname xcss (setq i (1- i)))) :vlax-false)
  )
  (setq xcss nil)
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ "\n따라단! 엑스클립영역이동 완료!")
  (princ)
); defun 종료
