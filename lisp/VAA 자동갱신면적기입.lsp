;=====================================================
;  VAA 자동갱신면적기입
;  만든이 김호영 (@hogiyo95)

;  객체의 면적이 바뀔때, 이에 연동되어
;  내용이 변하는 면적텍스트를 생성합니다.
;  파일이 무거워질 수 있으니 유의바랍니다.
;  명령어 "VAA"는 객체 각각의 면적,
;  "VAC"는 면적의 합과 차를 제공합니다.

;  제작: 2024.09.10
;=====================================================
 ; 함수 LM:acdoc
(defun LM:acdoc nil
    (eval (list 'defun 'LM:acdoc 'nil (vla-get-activedocument (vlax-get-acad-object))))
    (LM:acdoc)
); defun 종료
;-----------------------------------------------------
 ; 함수 LM:ObjectID
(defun LM:ObjectID (obj)
    (eval
        (list 'defun 'LM:ObjectID '( obj )
            (if
                (and
                    (vl-string-search "64" (getenv "PROCESSOR_ARCHITECTURE"))
                    (vlax-method-applicable-p (vla-get-utility (LM:acdoc)) 'getobjectidstring)
                )
                (list 'vla-getobjectidstring (vla-get-utility (LM:acdoc)) 'obj ':vlax-false)
               '(itoa (vla-get-objectid obj))
            )
        )
    )
    (LM:ObjectID obj)
); defun 종료
;-----------------------------------------------------
; 함수 GetVAApoint
(defun GetVAApoint (ent arr / ptld ptru ptmc ptrd)
  (vla-GetBoundingBox (vlax-ename->vla-object ent) 'ptld 'ptru)
  (setq ptld (vlax-safearray->list ptld))
  (setq ptru (vlax-safearray->list ptru))
  (setq ptmc (list (/ (+ (car ptld) (car ptru)) 2) (/ (+ (cadr ptld) (cadr ptru)) 2)))
  (setq ptrd (list (car ptru) (cadr ptld)))
  (cond
    ((= arr "L") ptld)
    ((= arr "M") ptmc)
    ((= arr "R") ptrd)
  )
); defun 종료
;-----------------------------------------------------
; 함수 VAAoperate
(defun VAAoperate (ent cmd txth arr sty / fmt *error* ipt str 
                   txtdat now7 now10 now11 now72 now73)
  (setq fmt "%lu6%pr2%ct8[1e-6]%th44")
  
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (redraw ent 4)
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ)
  ); 에러대응 함수설정
  
  (setq ipt (getpoint "\n면적이 표시될 곳을 찍어주세요: "))
  (if (not ipt) (setq ipt (GetVAApoint ent arr)))
  
  (setq str (strcat "%<\\AcObjProp Object(%<\\_ObjId " 
                    (LM:ObjectID (vlax-ename->vla-object ent)) 
                    ">%).Area \\f \"" fmt "\">%"
            )
  )
  (vla-addtext
      (vla-get-ModelSpace (vla-get-ActiveDocument (vlax-get-acad-object)))
      str
      (vlax-3D-point (trans ipt 1 0))
      txth
  )
  
  (setq txtdat (entget (entlast)))
  (setq now7 (cdr (assoc 7 txtdat)))
  (if (/= arr "L")
    (progn
      (setq now10 (cdr (assoc 10 txtdat)))
      (setq now11 (cdr (assoc 11 txtdat)))
      (setq now72 (cdr (assoc 72 txtdat)))
      (setq now73 (cdr (assoc 73 txtdat)))
      (if (= arr "M")
        (progn
          (setq txtdat (subst (cons 72 1) (cons 72 now72) txtdat))
          (setq txtdat (subst (cons 73 2) (cons 73 now73) txtdat))
          (setq txtdat (subst (cons 11 now10) (cons 11 now11) txtdat))
        )
        (progn
          (setq txtdat (subst (cons 72 2) (cons 72 now72) txtdat))
          (setq txtdat (subst (cons 11 now10) (cons 11 now11) txtdat))
        )
      )
    )
  )
  (if sty
    (setq txtdat (subst (cons 7 sty) (cons 7 now7) txtdat))
  )
  (entmod txtdat)
  (command "UNDO" "E")
); defun 종료

;-----------------------------------------------------
; VAA 메인명령어설정
;-----------------------------------------------------

(defun c:VAA (/ cmd ent entdat sty txth option kw kind VAAss)
  (setq cmd (getvar 'CMDECHO)) 
  (setvar 'CMDECHO 0)
  (setq VAAss (ssadd))
  (command "UNDO" "BE")
  (princ "\n자동갱신면적기입 명령접수! 파일이 무거워질 수도 있습니다")
  
  (vl-load-com)
  
  (if VAAtxt
    (progn
      (setq option "\n저장된 예시글꼴을 사용할까요? [예(Y)/아니오(N)] <Y>:")
      (setq kw (strcase (getstring option)))
      (if (/= kw "N") (setq kw "Y"))
      (if (= kw "Y") 
        (progn
          (setq sty (car VAAtxt))
          (setq txth (cadr VAAtxt))
        )
        (setq VAAtxt nil)
      )
      (setq kw nil)
    )
  )
  (if (not VAAtxt)
    (progn
      (setq ent (car (entsel "\n예시 글꼴이 있나요?")))
      (if ent 
        (progn
          (setq entdat (entget ent))
          (setq kind (cdr (assoc 0 entdat)))
          (if (or (= kind "TEXT") (= kind "MTEXT"))
            (progn
              (setq sty (cdr (assoc 7 entdat)))
              (setq txth (cdr (assoc 40 entdat)))
              (setq VAAtxt (list sty txth))
            )
          )
        )
      )
    )
  )
  

  (if (not sty) (setq sty nil))
  (if (not txth) 
    (setq txth (getreal (strcat "\n텍스트 높이 입력 <" (rtos (getvar "textsize") 2 2) ">:"))) 
  )

  
  (if (not VAAarr) (setq VAAarr "R"))
  (setq option (strcat "\n어떻게 정렬해드릴깝쇼?[좌측하단(L)/중앙(M)/우측하단(R)] <" VAAarr ">:"))
  (setq kw (strcase (getstring option)))
  (if (and (/= kw "L") (/= kw "M") (/= kw "R"))
    (setq kw VAAarr)
  )
  (setq VAAarr kw)
  

  
  (setq ent nil)
  (while (not ent) 
    (setq ent (car (entsel "\n면적을 연동시킬 객체를 골라주세요!")))
    (if ent 
      (progn
        (setq kind (cdr (assoc 0 (entget ent))))
        (if (not (or (= kind "ARC") (= kind "CIRCLE") (= kind "ELLIPSE") (= kind "HATCH")
                     (= kind "POLYLINE") (= kind "LWPOLYLINE") (= kind "REGION") (= kind "SPLINE")
                 )
            )
          (progn
            (princ "\n그 객체는 면적을 구할 수가 없어요~")
            (setq ent nil)
          )
        )
      )
    )
  )
  (redraw ent 3)
  (VAAoperate ent cmd txth kw sty)
  (redraw ent 4)
  (ssadd (entlast) VAAss)
  (while ent 
    (setq ent (car (entsel "\n면적을 연동시킬 객체를 골라주세요!")))
    (if ent 
      (progn
        (setq kind (cdr (assoc 0 (entget ent))))
        (if (not (or (= kind "ARC") (= kind "CIRCLE") (= kind "ELLIPSE") (= kind "HATCH")
                     (= kind "POLYLINE") (= kind "LWPOLYLINE") (= kind "REGION") (= kind "SPLINE")
                 )
            )
          (princ "\n그 객체는 면적을 구할 수가 없어요~")
          (progn
            (setvar 'CMDECHO 0)
            (command "UNDO" "BE")
            (redraw ent 3)
            (VAAoperate ent cmd txth kw sty)
            (redraw ent 4)
            (ssadd (entlast) VAAss)
          )
        )
      )
    )
  )
  (setq VAAss (cadr (sssetfirst nil VAAss)))
  (princ "\n따라단! 자동갱신면적기입 완료!")
  (setvar "CMDECHO" cmd)
  (princ)
)

;-----------------------------------------------------
; VAC 메인명령어설정
;-----------------------------------------------------
(defun c:VAC (/ *error* cmd ent entdat sty txth option kw kind fmt ipt str 
                   txtdat now7 now10 now11 now72 now73 plss mnss plval mnval i)
  (setq cmd (getvar "CMDECHO")) 
  (setvar 'CMDECHO 0)
  (command "UNDO" "BE")
  
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ)
  ); 에러대응 함수설정
  
  (princ "\n복수객체 자동갱신면적기입 명령접수! 파일이 무거워질 수도 있습니다")
  
  (vl-load-com)
  (setq fmt "%lu6%pr2%ct8[1e-6]%th44")
  (if VAAtxt
    (progn
      (setq option "\n저장된 예시글꼴을 사용할까요? [예(Y)/아니오(N)] <Y>:")
      (setq kw (strcase (getstring option)))
      (if (/= kw "N") (setq kw "Y"))
      (if (= kw "Y") 
        (progn
          (setq sty (car VAAtxt))
          (setq txth (cadr VAAtxt))
        )
        (setq VAAtxt nil)
      )
      (setq kw nil)
    )
  )
  (if (not VAAtxt)
    (progn
      (setq ent (car (entsel "\n예시 글꼴이 있나요?")))
      (if ent 
        (progn
          (setq entdat (entget ent))
          (setq kind (cdr (assoc 0 entdat)))
          (if (or (= kind "TEXT") (= kind "MTEXT"))
            (progn
              (setq sty (cdr (assoc 7 entdat)))
              (setq txth (cdr (assoc 40 entdat)))
              (setq VAAtxt (list sty txth))
            )
          )
        )
      )
    )
  )
  

  (if (not sty) (setq sty nil))
  (if (not txth) 
    (setq txth (getreal (strcat "\n텍스트 높이 입력 <" (rtos (getvar "textsize") 2 2) ">:"))) 
  )

  
  (if (not VACrr) (setq VACrr "R"))
  (setq option (strcat "\n어떻게 정렬해드릴깝쇼?[좌측하단(L)/중앙(M)/우측하단(R)] <" VACrr ">:"))
  (setq kw (strcase (getstring option)))
  (if (and (/= kw "L") (/= kw "M") (/= kw "R"))
    (setq kw VACrr)
  )
  (setq VACrr kw)
  
  (princ "\n면적을 합산할 객체들을 골라주세요!")
  (setq plss (ssget (list (cons -4 "<OR") (cons 0 "CIRCLE") (cons 0 "ELLIPSE") (cons 0 "HATCH") (cons 0 "ARC")
                          (cons 0 "POLYLINE") (cons 0 "LWPOLYLINE") (cons 0 "REGION") (cons 0 "SPLINE") (cons -4 "OR>")
                    )
             )
  )
  
  (princ "\n면적에서 제외할 객체를 골라주세요!")
  (setq mnss (ssget (list (cons -4 "<OR") (cons 0 "CIRCLE") (cons 0 "ELLIPSE") (cons 0 "HATCH") (cons 0 "ARC")
                          (cons 0 "POLYLINE") (cons 0 "LWPOLYLINE") (cons 0 "REGION") (cons 0 "SPLINE") (cons -4 "OR>")
                    )
             )
  )
  (setq plval nil)
  (setq mnval nil)
  (setq i 0)
  (repeat (sslength plss)
    (if (not plval) (setq plval ""))
    (setq plval (strcat plval 
                        (itoa (vla-get-objectID (vlax-ename->vla-object (ssname plss i)))) 
                        ">%).Area \\f \"%" fmt "\">%+%<\\AcObjProp Object(%<\\_ObjId "
                )
    )
    (setq i (1+ i))
  )
  (if mnss
    (progn
      (setq i 0)
      (repeat (sslength mnss)
        (if (not mnval) (setq mnval ""))
	      (setq mnval (strcat mnval
	      		                (itoa (vla-get-objectID (vlax-ename->vla-object (ssname mnss i))))
	      		                ">%).Area \\f \"" fmt "\">%-%<\\AcObjProp Object(%<\\_ObjId "
                    )
        )
        (setq i (1+ i))
      )
      (setq str (strcat "%<\\AcExpr (%<\\AcObjProp Object(%<\\_ObjId " 
                        (vl-string-right-trim "+%<\\AcObjProp Object(%<\\_ObjId " plval)
                        "%-%<\\AcObjProp Object(%<\\_ObjId "
                        (vl-string-right-trim "-%<\\AcObjProp Object(%<\\_ObjId " mnval)
                        "%) \\f \"" fmt "\">%"
                )
      )
    )
    (setq str (strcat "%<\\AcExpr (%<\\AcObjProp Object(%<\\_ObjId " 
                      (vl-string-right-trim "+%<\\AcObjProp Object(%<\\_ObjId " plval)
                      "%) \\f \"" fmt "\">%"
              )
    )
  )
  
  (setq ipt nil)
  (while (not ipt)
    (setq ipt (getpoint "\n면적이 표시될 곳을 찍어주세요: "))
  )
  
  (vla-addtext
      (vla-get-ModelSpace (vla-get-ActiveDocument (vlax-get-acad-object)))
      str
      (vlax-3D-point (trans ipt 1 0))
      txth
  )
  
  (setq txtdat (entget (entlast)))
  (setq now7 (cdr (assoc 7 txtdat)))
  (if (/= arr "L")
    (progn
      (setq now10 (cdr (assoc 10 txtdat)))
      (setq now11 (cdr (assoc 11 txtdat)))
      (setq now72 (cdr (assoc 72 txtdat)))
      (setq now73 (cdr (assoc 73 txtdat)))
      (if (= arr "M")
        (progn
          (setq txtdat (subst (cons 72 1) (cons 72 now72) txtdat))
          (setq txtdat (subst (cons 73 2) (cons 73 now73) txtdat))
          (setq txtdat (subst (cons 11 now10) (cons 11 now11) txtdat))
        )
        (progn
          (setq txtdat (subst (cons 72 2) (cons 72 now72) txtdat))
          (setq txtdat (subst (cons 11 now10) (cons 11 now11) txtdat))
        )
      )
    )
  )
  (if sty
    (setq txtdat (subst (cons 7 sty) (cons 7 now7) txtdat))
  )
  (entmod txtdat)
  (command "UNDO" "E")

  (princ "\n따라단! 복수객체 자동갱신면적기입 완료!")
  (setvar "CMDECHO" cmd)
  (princ)
)