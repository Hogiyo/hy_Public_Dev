;=====================================================
;  MXC 다중엑스클립
;  만든이 김호영 (@hogiyo95)

;  선택한 폴리선에 대해서 엑스클립을
;  다중으로 진행합니다.
;  원본은 남겨두고 복사를 통해
;  해당 영역 내부에 엑스클립해둡니다.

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
; MXC 명령어설정
;-----------------------------------------------------
(defun c:MXC (/ *error* cmd cpm wcs ucsch press i plss MXCss ent kind 
              blk blkdat dat360 entdat dat70 vtxlst recp dupblk)
  (setq press (ssget "I"))
  (setq cmd (getvar "CMDECHO"))
  (setq cpm (getvar "COPYMODE"))
  (setq wcs (getvar "WORLDUCS"))
  (setq ucsch nil)
  (setvar "CMDECHO" 0)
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
    (setq MXCss (cadr (sssetfirst nil MXCss)))
    (setvar "CMDECHO" 0)
    (setvar "COPYMODE" cpm)
    (if ucsch (command-s "UCS" "P"))
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ)
  )

  (if press
    (progn
      (setq i 0)
      (setq plss (ssadd))
      (repeat (sslength press)
        (setq ent (ssname press i))
        (setq kind (cdr (assoc 0 (entget ent))))
        (if (= kind "LWPOLYLINE")
          (ssadd ent plss)
        )
        (setq i (1+ i))
      )
    )
  )
  (if (not plss)
    (setq plss (ssget (list (cons 0 "LWPOLYLINE"))))
  )
  (repeat (setq i (sslength plss))
    (vla-highlight (vlax-ename->vla-object (ssname plss (setq i (1- i)))) :vlax-true)
  )
  (setq MXCss (ssadd))
  (setq blk nil)
  (while (not blk)
    (setq blk (car (entsel "\n엑스클립할 블록을 선택해주세요")))
    (setq blkdat (entget blk))
    (if (/= (cdr (assoc 0 blkdat)) "INSERT")
      (setq blk nil)
    )
  )
  (if (assoc 360 blkdat) 
    (setq dat360 T)
    (setq dat360 nil)
  )
  (if (zerop wcs)
    (progn
      (command "UCS" "W")
      (setq ucsch T)
    )
  )
  
  (setvar "COPYMODE" cpm)
  (setq i 0)
  (repeat (sslength plss)
    (setq ent (ssname plss i))
    (setq entdat (entget ent))
    (setq dat70 (cdr (assoc 70 entdat)))
    (setq vtxlst (GetPolyVtx entdat))
    (setq recp (hy_Rectanglep vtxlst dat70))
    (if recp 
      (if dat360
        (progn
          (command "_.COPY" blk "" (list 0 0) (list 0 0))
          (setq dupblk (entlast))
          (ssadd dupblk MXCss)
          (command "_.XCLIP" dupblk "" "N" "Y" "R" (car recp) (cadr recp))
        )
        (progn
          (command "_.COPY" blk "" (list 0 0) (list 0 0))
          (setq dupblk (entlast))
          (ssadd dupblk MXCss)
          (command "_.XCLIP" dupblk "" "N" "R" (car recp) (cadr recp))
        )
      )
      (if dat70q 
        (if dat360
          (progn
            (command "_.COPY" blk "" (list 0 0) (list 0 0))
            (setq dupblk (entlast))
            (ssadd dupblk MXCss)
            (command "_.XCLIP" dupblk "" "N" "Y" "S" ent)
          )
          (progn
            (command "_.COPY" blk "" (list 0 0) (list 0 0))
            (setq dupblk (entlast))
            (ssadd dupblk MXCss)
            (command "_.XCLIP" dupblk "" "N" "S" ent)
          )
        )
      )
    )
    (setq i (1+ i))
  )
  
  (repeat (setq i (sslength plss))
    (vla-highlight (vlax-ename->vla-object (ssname plss (setq i (1- i)))) :vlax-false)
  )
  (setq plss nil)
  (setq MXCss (cadr (sssetfirst nil MXCss)))
  (setvar "COPYMODE" cpm)
  (if ucsch (command "UCS" "P"))
  (setq ucsch nil)
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ "\n따라단! 다중엑스클립 완료!")
  (princ)
); defun 종료
