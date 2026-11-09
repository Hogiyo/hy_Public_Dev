;=====================================================
;  CAA 내부점선택영역면적
;  만든이 김호영 (@hogiyo95)

;  Coordinates Area Auto
;  내부의 점을 선택하여 닫힌영역의 면적을 기입합니다.
;  선택한 점이 위치한 닫힌영역을 자동으로 확인하고,
;  해당 영역의 중앙에 면적을 입력합니다.
;  영역은 계속 선택할 수 있으며 엔터로 종료합니다.
;  "BOUNDARY"명령을 사용하여 영역을 구하기때문에,
;  중첩상태가 복잡할 경우엔 사용을 권장드리지 않습니다.

;  제작: 2024.03.27
;=====================================================
; 함수 CAAoperate
(defun CAAoperate (pnt hdObj / blabla i hdname BARlst maxBAR BAR
                      bndent entl obj mostL mostD mostR mostU 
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
    (list pnt)
  )
  (setq mostL nil)
  (setq mostD nil)
  (setq mostR nil)
  (setq mostU nil)
  (setq bndent (entnext entl))
  (if bndent  
    (progn
      (ssadd bndent bndss)
      (setq obj (vlax-ename->vla-object bndent))
      (setq BARlst (list (vla-get-area obj)))
      
      (vla-GetBoundingBox obj 'ptld 'ptru)
      (setq ptld (vlax-safearray->list ptld))
      (setq ptru (vlax-safearray->list ptru))
      (setq mostL (car ptld))
      (setq mostD (cadr ptld))
      (setq mostR (car ptru))
      (setq mostU (cadr ptru))
      
      (while (entnext bndent)
        (setq bndent (entnext bndent))
        (ssadd bndent bndss)
        (setq obj (vlax-ename->vla-object bndent))
        (setq BARlst (cons (vla-get-area obj) BARlst))
        
        (vla-GetBoundingBox obj 'ptld 'ptru)
        (setq ptld (vlax-safearray->list ptld))
        (setq ptru (vlax-safearray->list ptru))
        (setq mostL (min mostL (car ptld)))
        (setq mostD (min mostD (cadr ptld)))
        (setq mostR (max mostR (car ptru)))
        (setq mostU (max mostU (cadr ptru)))
      )
      (command "_ERASE" bndss "")
      
      (setq ptmc (list (/ (+ mostL mostR) 2) (/ (+ mostD mostU) 2)))
      (if (= (length BARlst) 1)
        (setq BAR (car BARlst))
        (progn
          (setq maxBAR (apply 'max BARlst))
          (setq BARlst (vl-remove maxBAR BARlst))
          (setq BAR maxBAR)
          (foreach yoso BARlst
            (setq BAR (- BAR yoso))
          )
        )
      )
      (if (> BAR 0) 
        (setq BAR (/ (float BAR) 1000000.0))
        (setq ptmc nil)
      )
    )
    (setq ptmc nil)
  )
  (setq i 0)
  (if hdObj
    (repeat (sslength hdObj)
      (setq hdname (ssname hdObj i))
      (setq i (1+ i))
      (vlax-put-property (vlax-ename->vla-object hdname) 'Visible :vlax-true)
    )
  )

  (if ptmc
    (list BAR ptmc)
    (list 0 pnt)
  )
); defun 종료

;-----------------------------------------------------
; CAA 명령어설정
;-----------------------------------------------------
(defun c:CAA (/ *error* cmd osm hlm hld hbr hdObj hdname i 
              pnt CAAss txth doc space result show)
  (setq cmd (getvar 'CMDECHO))
  (setq osm (getvar 'OSMODE))
  (setq hlm (getvar 'HPISLANDDETECTIONMODE))
  (setq hld (getvar 'HPISLANDDETECTION))
  (setq hbr (getvar 'HPBOUNDRETAIN))
  (princ "\n내부점선택 영역면적 명령접수!")
  
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar 'CMDECHO 0)
    (setvar 'OSMODE osm)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (if hlm (setvar 'HPISLANDDETECTIONMODE hlm))
    (setvar 'HPISLANDDETECTION hld)
    (setvar 'HPBOUNDRETAIN hbr)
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
    (setq CAAss (cadr (sssetfirst nil CAAss)))
    (princ)
  )
  (setvar 'CMDECHO 0)
  (command "UNDO" "BE")
  (setvar 'OSMODE 0)
  (if hlm (setvar 'HPISLANDDETECTIONMODE 1))
  (setvar 'HPISLANDDETECTION 2)
  (setvar 'HPBOUNDRETAIN 1)
  (setq doc (vla-get-activedocument (vlax-get-acad-object)))
  (cond
    ((= (vla-get-activespace doc) 1) (setq space (vla-get-modelspace doc)))
    ((= (vla-get-activespace doc) 0) (setq space (vla-get-paperspace doc)))
  )
  (if (not CAAtxt) (setq CAAtxt (getvar "textsize")))
  (setq txth (getreal (strcat "\n텍스트 높이 입력 <" (rtos CAAtxt 2 2) ">:"))) 
  (if (not txth) 
    (setq txth CAAtxt)
    (setq CAAtxt txth)
  )
  
  (setq CAAss (ssadd))
  (setq pnt (getpoint "\n영역내부 점을 선택해주세요 :"))
  (while pnt
    (setq hdObj (ssget "A" (list (cons 0 "text,mtext"))))
    (setq result (CAAoperate pnt hdObj))
    (if (zerop (car result))
      (setq show "영역확인불가")
      (if (= (rtos (car result) 2 0) (rtos (car result) 2 2))
        (setq show (strcat (rtos (car result) 2 2) ".00"))
        (if (= (rtos (car result) 2 1) (rtos (car result) 2 2))
          (setq show (strcat (rtos (car result) 2 2) "0"))
          (setq show (rtos (car result) 2 2))
        )
      )
    )
    (entmake (list 
               (cons 0 "TEXT")
               (cons 100 "AcDbEntity")
               (cons 100 "AcDbText")
               (cons 1 show)
               (cons 7 "STANDARD")
               (cons 10 (cadr result))
               (cons 11 (cadr result))
               (cons 40 txth)
               (cons 72 1)
               (cons 73 2)
             )
    )
    (ssadd (entlast) CAAss)
    (setq pnt (getpoint "\n영역내부 점을 선택해주세요 :"))
  )
  (setq CAAss (cadr (sssetfirst nil CAAss)))
  (if hlm (setvar 'HPISLANDDETECTIONMODE hlm))
  (setvar 'HPISLANDDETECTION hld)
  (setvar 'HPBOUNDRETAIN hbr)
  (setvar 'OSMODE osm)
  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)
  (princ "\n따라단! 내부점선택 영역면적 기입완료!")
  (princ)
); defun 종료
