;=====================================================
;  SES 특급유사선택
;  만든이 김호영 (@hogiyo95)

;  Select Especially Similar
;  선택한객체에 대해 유사선택을 하는데,
;  객체의 모양, 크기, 내용 등도 반영토록 하였습니다.
;  'SELECTSIMILAR'의 설정값에 영향을 받습니다.
;  영역을 지정하지 않으면 전체를 대상으로 잡습니다.
;  오른쪽으로 그리는 영역은 내부객체만,
;  왼쪽으로 그리는 영역은 걸침객체까지
;  선택되도록 하였습니다.

;  제작: 2024.06.04
;=====================================================
;-----------------------------------------------------
; 보조함수설정
;-----------------------------------------------------
; 함수 SSMCaseList
(defun SSMCaseList (ssm id / onlst onlstB onlstF cslst1 cslst2)
  (setq onlst '(1 2 4 8 16 32 64 128))
  (setq onlstB (cdr (member id onlst)))
  (setq onlstF (reverse (cdr (member id (reverse onlst)))))
  (setq onlst (append onlstF onlstB))
  (setq cslst1 '(0))
  (foreach yoso onlst
    (setq cslst2 (mapcar '(lambda (x) (+ yoso x)) cslst1))
    (setq cslst1 (append cslst1 cslst2))
  )
  (if (member ssm cslst1) nil T)
); defun 종료
;-----------------------------------------------------
; 함수 BeSuit
(defun BeSuit (a b tol)
  (< (abs (- b a)) tol)
); defun 종료
;-----------------------------------------------------
; 함수 BeSuitPnt
(defun BeSuitPnt (pnt1 pnt2 tol)
  (< (sqrt (+ (expt (- (car pnt2) (car pnt1)) 2) 
              (expt (- (cadr pnt2) (cadr pnt1)) 2)
           )
     ) 
     tol
  )
); defun 종료
;-----------------------------------------------------
; 함수 ESArcp
(defun ESArcp (ref50 ref51 ent50 ent51 tol / refang entang)
  (setq refang (- ref51 ref50))
  (while (or (> refang pi) (< refang (- pi)))
    (if (> refang pi) (setq refang (- refang (* 2 pi))))
    (if (< refang (- pi)) (setq refang (+ refang (* 2 pi))))
  )
  (setq entang (- ent51 ent50))
  (while (or (> entang pi) (< entang (- pi)))
    (if (> entang pi) (setq entang (- entang (* 2 pi))))
    (if (< entang (- pi)) (setq entang (+ entang (* 2 pi))))
  )
  (BeSuit refang entang (/ (float tol) 100))
); defun 종료
;-----------------------------------------------------
; 함수 ESPolyp
(defun ESPolyp (refdat entdat tol code / refVlst refcar refcadr refang reflen
                mirVlst mircadr mirang entVlst entcar entcadr entang entlen 
                angcha mangcha flag i refvtx mirvtx entvtx polvtx mpolvtx)
  (setq refVlst nil)
  (foreach yoso refdat
    (if (= (car yoso) code)
      (setq refVlst (cons (list (car (cdr yoso)) (cadr (cdr yoso))) refVlst))
    )
  )
  (if refVlst 
    (progn
      (setq refVlst (reverse refVlst))
      ;(princ "\nref정점리스트: ")
      ;(princ refVlst)
      (setq refcar (car refVlst))
      (setq reflen (length refVlst))
      (if (> reflen 1) 
        (progn
          (setq refcadr (cadr refVlst))
          (setq refang (angle refcar refcadr))
          (setq mirVlst (mapcar '(lambda (x) (if (caddr refcar) 
                                               (list (car x) (- (cadr x) (* 2 (- (cadr x) (cadr refcar)))) (caddr x))
                                               (list (car x) (- (cadr x) (* 2 (- (cadr x) (cadr refcar)))))
                                             )
                                 )
                                refVlst
                        )
          )
          (setq mircadr (cadr mirVlst))
          (setq mirang (angle refcar mircadr))
        )
      )
    )
    (setq reflen 0)
  )

  (setq entVlst nil)
  (foreach yoso entdat
    (if (= (car yoso) code)
      (setq entVlst (cons (list (car (cdr yoso)) (cadr (cdr yoso))) entVlst))
    )
  )
  (if entVlst 
    (progn
      (setq entVlst (reverse entVlst))
      ;(princ "\nent정점리스트: ")
      ;(princ entVlst)
      (setq entcar (car entVlst))
      (setq entlen (length entVlst))
      (if (> entlen 1) 
        (progn
          (setq entcadr (cadr entVlst))
          (setq entang (angle entcar entcadr))
        )
      )
    )
    (setq entlen 0)
  )

  (if (= reflen entlen)
    (cond 
      ((= reflen 0) T)
      ((= reflen 1) T)
      ((= reflen 2) (if (BeSuit (distance refcar refcadr) (distance entcar entcadr) tol) T nil))
      ((> reflen 2) 
       (progn
         (setq angcha (- entang refang))
         (setq mangcha (- entang mirang))
         (setq i 0)
         (setq flag T)
         (while (and flag (< i (1- reflen)))
           (setq i (1+ i))
           (setq refvtx (nth i refVlst))
           (setq mirvtx (nth i mirVlst))
           (setq entvtx (nth i entVlst))
           (setq polvtx (polar entcar (+ angcha (angle refcar refvtx)) (distance refcar refvtx)))
           (setq mpolvtx (polar entcar (+ mangcha (angle refcar mirvtx)) (distance refcar mirvtx)))
           ;(princ "\n")
           ;(princ polvtx)
           (if (not (or (BesuitPnt entvtx polvtx tol) (BesuitPnt entvtx mpolvtx tol)))
             (setq flag nil)
           )
         )
         flag
      ))
    )
    nil
  )
); defun 종료
;-----------------------------------------------------
; 함수 ESOldPolyp
(defun ESOldPolyp (refent ent tol / refVlst entVlst VLarray i xv yv zv
                   refcar refcadr refang reflen mirVlst mircadr mirang
                   entcar entcadr entang entlen angcha mangcha flag 
                   i refvtx mirvtx entvtx polvtx mpolvtx)
  (setq refVlst nil)
  (setq VLarray 
         (vlax-safearray->list 
           (vlax-variant-value (vlax-get-property (vlax-ename->vla-object refent) "Coordinates"))
         )
  )
  (setq i 0)
  (repeat (/ (length VLarray) 3)
    (setq xv (nth i VLarray))
    (setq i (1+ i))
    (setq yv (nth i VLarray))
    (setq i (1+ i))
    (setq zv (nth i VLarray))
    (setq refVlst (cons (list xv yv zv) refVlst))
    (setq i (1+ i))
  )
  (setq refVlst (reverse refVlst))
  (setq entVlst nil)
  (setq VLarray 
         (vlax-safearray->list 
           (vlax-variant-value (vlax-get-property (vlax-ename->vla-object ent) "Coordinates"))
         )
  )
  (setq i 0)
  (repeat (/ (length VLarray) 3)
    (setq xv (nth i VLarray))
    (setq i (1+ i))
    (setq yv (nth i VLarray))
    (setq i (1+ i))
    (setq zv (nth i VLarray))
    (setq entVlst (cons (list xv yv zv) entVlst))
    (setq i (1+ i))
  )
  (setq entVlst (reverse entVlst))
  
  (setq refcar (car refVlst))
  (setq reflen (length refVlst))
  (if (> reflen 1) 
    (progn
      (setq refcadr (cadr refVlst))
      (setq refang (angle refcar refcadr))
      (setq mirVlst (mapcar '(lambda (x) (list (car x) 
                                               (- (cadr x) (* 2 (- (cadr x) (cadr refcar)))) 
                                               (caddr x)
                                         )
                             )
                            refVlst
                    )
      )
      (setq mircadr (cadr mirVlst))
      (setq mirang (angle refcar mircadr))
    )
  )
  (setq entcar (car entVlst))
  (setq entlen (length entVlst))
  (if (> entlen 1) 
    (progn
      (setq entcadr (cadr entVlst))
      (setq entang (angle entcar entcadr))
    )
  )
  
  (if (= reflen entlen)
    (cond 
      ((= reflen 1) T)
      ((= reflen 2) (if (BeSuit (distance refcar refcadr) (distance entcar entcadr) tol) T nil))
      ((> reflen 2) 
       (progn
         (setq angcha (- entang refang))
         (setq mangcha (- entang mirang))
         (setq i 0)
         (setq flag T)
         (while (and flag (< i (1- reflen)))
           (setq i (1+ i))
           (setq refvtx (nth i refVlst))
           (setq mirvtx (nth i mirVlst))
           (setq entvtx (nth i entVlst))
           (setq polvtx (polar entcar (+ angcha (angle refcar refvtx)) (distance refcar refvtx)))
           (setq mpolvtx (polar entcar (+ mangcha (angle refcar mirvtx)) (distance refcar mirvtx)))
           ;(princ "\n")
           ;(princ polvtx)
           (if (not (or (BesuitPnt entvtx polvtx tol) (BesuitPnt entvtx mpolvtx tol)))
             (setq flag nil)
           )
         )
         flag
      ))
    )
    nil
  )
); defun 종료
;-----------------------------------------------------
; 함수 ESBulgep
(defun ESBulgep (refdat entdat tol code / refBlst refcar reflen
                entBlst entcar entlen flag i refblg entblg)
  (setq refBlst nil)
  (foreach yoso refdat
    (if (= (car yoso) code)
      (if (not (zerop (cdr yoso)))
        (setq refBlst (cons (cdr yoso) refBlst))
      )
    )
  )
  (setq entBlst nil)
  (foreach yoso entdat
    (if (= (car yoso) code)
      (if (not (zerop (cdr yoso)))
        (setq entBlst (cons (cdr yoso) entBlst))
      )
    )
  )
  (if refBlst
    (if entBlst
      (progn
        (setq refBlst (reverse refBlst))
        (setq refcar (car refBlst))
        (setq reflen (length refBlst))
        (setq entBlst (reverse entBlst))
        (setq entcar (car entBlst))
        (setq entlen (length entBlst))
        (if (= reflen entlen)
          (if (BeSuit (abs refcar) (abs entcar) tol)
            (if (BeSuit refcar entcar tol)
              (progn
                (setq i 0)
                (setq flag T)
                (while (and (< i (1- reflen)) flag)
                  (setq i (1+ i))
                  (setq refblg (nth i refBlst))
                  (setq entblg (nth i entBlst))
                  (if (not (Besuit refblg entblg tol))
                    (setq flag nil)
                  )
                )
                flag
              )
              (progn
                (setq i 0)
                (setq flag T)
                (while (and (< i (1- reflen)) flag)
                  (setq i (1+ i))
                  (setq refblg (nth i refBlst))
                  (setq entblg (nth i entBlst))
                  (if (not (Besuit refblg (- entblg) tol))
                    (setq flag nil)
                  )
                )
                flag
              )
            )
            nil
          )
          nil
        )
      )
      nil
    )
    (if entBlst nil T)
  )
); defun 종료

;-----------------------------------------------------
; SES 명령어설정
;-----------------------------------------------------
(defun c:SES (/ *error* osm ssm tol prmlst simlst ssi p1 p2 wc 
              refent refdat ref0 simss i ent entdat SESss)
  (setq osm (getvar "OSMODE"))
  (setq ssm (getvar "SELECTSIMILARMODE"))
  (if (not ssm) (setq ssm 130))
  (setq prmlst (mapcar '(lambda (x) (SSMCaseList ssm x)) '(1 2 4 8 16 32 64 128)))
  (setq tol (/ (float 1) (expt 10 (getvar "LUPREC"))))
  (setq simlst nil)
  
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar "OSMODE" osm)
    (princ)
  )
  (setq ssi (ssget "I"))
  (if ssi 
    (if (= 1 (sslength ssi))
      (setq refent (list (ssname ssi 0) nil))
    )
  )
  (if (not refent) (setq refent (entsel "\n기준이 될 객체를 선택해주세요")))
  (while (not refent)
    (setq refent (entsel "\n기준이 될 객체를 선택좀 해주세요"))
  )
  (setq refdat (entget (car refent)))
  (setq simlst (cons (assoc 0 refdat) simlst))
  (setq ref0 (cdr (assoc 0 refdat)))
  (if (nth 0 prmlst) 
    (if (assoc 62 refdat)
      (setq simlst (cons (assoc 62 refdat) simlst))
      (setq simlst (cons (cons 62 256) simlst))
    )
  )
  (if (nth 1 prmlst) 
    (setq simlst (cons (assoc 8 refdat) simlst))
  )
  (if (nth 2 prmlst) 
    (if (assoc 6 refdat)
      (setq simlst (cons (assoc 6 refdat) simlst))
      (setq simlst (cons (cons 6 "BYLAYER") simlst))
    )
  )
  (if (nth 3 prmlst) 
    (if (assoc 48 refdat)
      (setq simlst (cons (assoc 48 refdat) simlst))
      (setq simlst (cons (cons 48 1.0) simlst))
    )
  )
  (if (nth 4 prmlst) 
    (setq simlst (cons (assoc 370 refdat) simlst))
  )
  (if (and (nth 5 prmlst) (assoc 390 refdat))
    (setq simlst (cons (assoc 390 refdat) simlst))
  )
  (if (and (nth 6 prmlst) (assoc 7 refdat))
    (setq simlst (cons (assoc 7 refdat) simlst)) 
  )
  (if (and (nth 6 prmlst) (assoc 3 refdat))
    (setq simlst (cons (assoc 3 refdat) simlst)) 
  )
  (if (and (nth 7 prmlst) (or (= ref0 "INSERT") (= ref0 "IMAGE"))) 
    (setq simlst (cons (assoc 2 refdat) simlst))
  )
  
  (princ "\n영역을 지정해주세요")
  (setvar "OSMODE" 0)
  (setq p1 (getpoint "\n한쪽 코너 지정(두번째 코너가 왼쪽이면 걸친객체도 선택함) :"))
  (if p1 
    (progn
      (setq p2 (getcorner p1 "\n반대쪽 코너 지정 :"))
      (if (> (car p2) (car p1)) (setq wc "W") (setq wc "C"))
      (if (= wc "W")
        (setq simss (ssget "WP" 
                          (list p1 (list (car p1) (cadr p2)) p2 (list (car p2) (cadr p1))) 
                          (reverse simlst)
                   )
        )
        (setq simss (ssget "CP" 
                          (list p1 (list (car p1) (cadr p2)) p2 (list (car p2) (cadr p1))) 
                          (reverse simlst)
                   )
        )
      )
    )
    (setq simss (ssget "A" (reverse simlst)))
  )
  (setvar "OSMODE" osm)
  
  (setq SESss (ssadd))
  (if simss
    (progn
      (setq i 0)
      (repeat (sslength simss)
        (setq ent (ssname simss i))
        (setq entdat (entget ent))
        ;(princ "\n")
        ;(princ entdat)
        (cond
          ((= ref0 "ARC") 
           (if (and 
                 (= (cdr (assoc 40 refdat)) (cdr (assoc 40 entdat))) 
                 (ESArcp (cdr (assoc 50 refdat)) (cdr (assoc 51 refdat)) (cdr (assoc 50 entdat)) (cdr (assoc 51 entdat)) tol)
               )
             (ssadd ent SESss)
          ))
          ((= ref0 "CIRCLE") 
           (if (= (cdr (assoc 40 refdat)) (cdr (assoc 40 entdat)))
             (ssadd ent SESss)
          ))
          ((= ref0 "DIMENSION") 
           (if (and 
                 (= (cdr (assoc 70 refdat)) (cdr (assoc 70 entdat)))
                 (= (cdr (assoc 71 refdat)) (cdr (assoc 71 entdat)))
                 (= (cdr (assoc 42 refdat)) (cdr (assoc 42 entdat)))
               )
             (ssadd ent SESss)
          ))
          ((= ref0 "HATCH") 
           (if (and 
                 (= (cdr (assoc 2 refdat)) (cdr (assoc 2 entdat)))
                 (ESPolyp refdat entdat tol 11)
                 (ESBulgep refdat entdat tol 40)
               )
             (ssadd ent SESss)
          ))
          ((= ref0 "INSERT") 
           (if (and 
                 (= (cdr (assoc 41 refdat)) (cdr (assoc 41 entdat)))
                 (= (cdr (assoc 42 refdat)) (cdr (assoc 42 entdat)))
                 (= (cdr (assoc 43 refdat)) (cdr (assoc 43 entdat)))
               )
             (ssadd ent SESss)
          ))
          ((= ref0 "LINE") 
           (if (BeSuit (distance (cdr (assoc 10 refdat)) (cdr (assoc 11 refdat))) 
                       (distance (cdr (assoc 10 entdat)) (cdr (assoc 11 entdat)))
                       tol
               )
             (ssadd ent SESss)
          ))
          ((= ref0 "LWPOLYLINE") 
           (if (and 
                 (= (cdr (assoc 90 refdat)) (cdr (assoc 90 entdat)))
                 (= (cdr (assoc 70 refdat)) (cdr (assoc 70 entdat)))
                 (ESPolyp refdat entdat tol 10)
                 (ESBulgep refdat entdat (/ (float tol) 100) 42)
               )
             (ssadd ent SESss)
          ))
          ((= ref0 "POLYLINE") 
           (if (and 
                 (= (cdr (assoc 30 refdat)) (cdr (assoc 30 entdat)))
                 (= (cdr (assoc 70 refdat)) (cdr (assoc 70 entdat)))
                 (ESOldPolyp (car refent) ent tol)
               )
             (ssadd ent SESss)
          ))
          ((= ref0 "SPLINE") 
           (if (and 
                 (= (cdr (assoc 71 refdat)) (cdr (assoc 71 entdat)))
                 (= (cdr (assoc 72 refdat)) (cdr (assoc 72 entdat)))
                 (= (cdr (assoc 73 refdat)) (cdr (assoc 73 entdat)))
                 (ESPolyp refdat entdat tol 10)
                 (if (and (assoc 11 refdat) (assoc 11 entdat)) (ESPolyp refdat entdat tol 11) T)
               )
             (ssadd ent SESss)
          ))
          ((= ref0 "TEXT") 
           (if (and 
                 (= (cdr (assoc 40 refdat)) (cdr (assoc 40 entdat)))
                 (= (cdr (assoc 72 refdat)) (cdr (assoc 72 entdat)))
                 (= (cdr (assoc 73 refdat)) (cdr (assoc 73 entdat)))
                 (= (cdr (assoc 1 refdat)) (cdr (assoc 1 entdat)))
               )
             (ssadd ent SESss)
          ))
          ((= ref0 "MTEXT") 
           (if (and 
                 (= (cdr (assoc 90 refdat)) (cdr (assoc 90 entdat)))
                 (= (cdr (assoc 71 refdat)) (cdr (assoc 71 entdat)))
                 (= (cdr (assoc 76 refdat)) (cdr (assoc 76 entdat)))
                 (= (cdr (assoc 1 refdat)) (cdr (assoc 1 entdat)))
               )
             (ssadd ent SESss)
          ))
          ((= ref0 "WIPEOUT") 
           (if (and 
                 (= (cdr (assoc 71 refdat)) (cdr (assoc 71 entdat)))
                 (ESPolyp refdat entdat tol 14)
               )
             (ssadd ent SESss)
          ))
          (T (ssadd ent SESss))
        )
        (setq i (1+ i))
      )
    )
  )

  (setq SESlen (sslength SESss))
  (cond
    ((= SESlen 0) (princ "\n에러발생!! 에러발생!!"))
    ((= SESlen 1) (princ "\n이 객체와 특별히 비슷한 객체는 없습니다."))
    ((> SESlen 1) (princ (strcat "\n선택한 객체를 포함하여, 특별히 비슷한 객체 " (itoa SESlen) "개를 찾았습니다.")))
  )
  (sssetfirst nil SESss)
  (princ)
);defun 종료
