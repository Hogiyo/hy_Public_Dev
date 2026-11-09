;=====================================================
;  TRS 선택레이어제외트림
;  만든이 김호영 (@hogiyo95)

;  선택한 객체의 레이어를 제외하고 트림을 합니다.
;  트림에서 제외할 레이어의 객체를 미선택시, 
;  자르는 객체의 레이어를 적용합니다.
;  "TRIM"의 절단모서리(T)방식으로 작동하며,
;  엔터를 통해 종료합니다.

;  제작: 2024.01.29
;=====================================================


(defun c:TRS (/ cutss cmd osm *error* nocutss YLlist i
              clay ent1 laynm vlalay yosdat yoslay)
  (princ "\n자를 객체를 선택해주시죠")
  (setq cutss (ssget))
  (setq cmd (getvar "CMDECHO"))
  (setq osm (getvar "OSMODE"))
  
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar "OSMODE" osm)
    (if YLlist
      (foreach yoso YLlist
        (vla-put-lock (vla-item vlalay yoso) :vlax-false)
      )
    )
    (setq i 0)
    (repeat (sslength cutss)
      (vla-highlight (vlax-ename->vla-object (ssname cutss i)) :vlax-false)
      (setq i (1+ i))
    )
    (setvar "CLAYER" clay)
    (if (tblsearch "layer" laynm)
      (command-s ".-LAYDEL" "N" laynm "" "Y")
    )
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ "\n두둥탁")
    (princ)
  ); 에러대응 함수설정
  
  (defun TRSoperateT (cutss / tpnt)
    (setvar "CMDECHO" 0)
    (setq i 0)
    (repeat (sslength cutss)
      (vla-highlight (vlax-ename->vla-object (ssname cutss i)) :vlax-true)
      (setq i (1+ i))
    )
    (setq tpnt (getpoint "\n엔터입력시 종료"))
    (if tpnt
      (progn
        (command "_TRIM" "" "T" cutss "" tpnt pause "")
        (TRSoperateT cutss)
      )
    )
  ); 내부루프 함수설정
  
  (setq clay (getvar "CLAYER"))
  (command "UNDO" "BE")
  
  (setq vlalay (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))))
  (setq i 1)
  (setq laynm (strcat "##imsi-layer0" (itoa i) "##"))
  (while (tblsearch "layer" laynm)
    (setq i (1+ i))
    (setq laynm (strcat "##imsi-layer0" (itoa i) "##"))
  );if 종료
  (vla-add vlalay laynm)
  (setvar "CLAYER" laynm)
  (setq YLlist nil)
  (princ "\n트림에서 제외할 레이어에 속한 객체선택 (미선택시 자르는 객체의 레이어 제외)")
  (setq nocutss (ssget))
  (if (not nocutss) (setq nocutss cutss))
  (setq i 0)
  (repeat (sslength nocutss)
    (setq ent1 (ssname nocutss i))
    (setq yosdat (entget ent1))
    (setq yoslay (cdr (assoc 8 yosdat)))
    (if (not (member yoslay YLlist))
      (progn
        (setq YLlist (cons yoslay YLlist))
      )
    )
    (setq i (1+ i))
  )
  
  (foreach yoso YLlist
    (vla-put-lock (vla-item vlalay yoso) :vlax-true)
  )
  (setvar "OSMODE" 0)
  (TRSoperateT cutss)
  
  (foreach yoso YLlist
    (vla-put-lock (vla-item vlalay yoso) :vlax-false)
  )
  (setq i 0)
  (repeat (sslength cutss)
    (vla-highlight (vlax-ename->vla-object (ssname cutss i)) :vlax-false)
    (setq i (1+ i))
  )
  (setvar "CLAYER" clay)
  (setvar "OSMODE" osm)
  (command ".-LAYDEL" "N" laynm "" "Y")
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ "\n두둥탁")
  (princ)
)