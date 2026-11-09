;=====================================================
;  ASS 영역내유사선택
;  만든이 김호영 (@hogiyo95)

;  Area Select Similar
;  캐드의 기본기능인 SELECTSIMILAR를
;  지정영역 안에서 작동케합니다.
;  오른쪽으로 그리는 영역은 내부객체만,
;  왼쪽으로 그리는 영역은 걸침객체까지
;  선택되도록 하였습니다.

;  제작: 2024.02.06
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
; 함수 SimilarDatList
(defun SimilarDatList (ent prmlst / dat dat0 dat62 
                       dat8 dat6 dat48 dat370 dat390
                       dat7 dat3 dat2 datlst)
  (setq dat (entget ent))
  (setq dat0 (assoc 0 dat))
  (if (nth 0 prmlst) 
    (setq dat62 (assoc 62 dat))
    (setq dat62 nil)
  )
  (if (nth 1 prmlst)
    (setq dat8 (assoc 8 dat))
    (setq dat8 nil)
  )
  (if (nth 2 prmlst)
    (setq dat6 (assoc 6 dat))
    (setq dat6 nil)
  )
  (if (nth 3 prmlst)
    (setq dat48 (assoc 48 dat))
    (setq dat48 nil)
  )
  (if (nth 4 prmlst)
    (setq dat370 (assoc 370 dat))
    (setq dat370 nil)
  )
  (if (nth 5 prmlst)
    (setq dat390 (assoc 390 dat))
    (setq dat390 nil)
  )
  (if (nth 6 prmlst)
    (progn
      (setq dat7 (assoc 7 dat))
      (setq dat7 nil)
    )
    (progn
      (setq dat3 (assoc 3 dat))
      (setq dat3 nil)
    )
  )
  (if (and (nth 7 prmlst) 
           (or 
             (= (cdr dat0) "INSERT")
             (= (cdr dat0) "IMAGE")
           )
      )
    (setq dat2 (assoc 2 dat))
    (setq dat2 nil)
  )
  (setq datlst (list dat0 dat62 dat8 dat6 dat48 dat370 dat390 dat7 dat3 dat2))
  (setq datlst (mapcar '(lambda (x) (if x (cdr x) nil)) datlst))
); defun 종료
;-----------------------------------------------------
;   함수 TransVtxlst
(defun TransVtxlst (vtxlst j k / i vtx translst)
  (setq i 0)
  (setq translst nil)
  (repeat (length vtxlst)
    (setq vtx (nth i vtxlst))
    (setq translst (cons (trans vtx j k) translst))
    (setq i (1+ i))
  )
  (reverse translst)
); defun 종료

;-----------------------------------------------------
; 메인명령어설정
;-----------------------------------------------------
(defun c:ASS (/ *error* i ssm osm refss reflen prmlst ref0 lst0 reflst 
              lstlst p1 p2 wc ents ent entlst ssss j vtxlst) 
  (setq ssm (getvar "SELECTSIMILARMODE"))
  (setq osm (getvar "OSMODE"))
  (prompt "\n유사선택을 할 객체를 선택해주세요") 
  (setq refss (ssget))
  
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if refss
      (repeat (setq i (sslength refss))
        (vla-highlight (vlax-ename->vla-object (ssname refss (setq i (1- i)))) :vlax-false)
      )
      (repeat (setq i (sslength ssss))
        (vla-highlight (vlax-ename->vla-object (ssname ssss (setq i (1- i)))) :vlax-false)
      )
    )
    (setvar "OSMODE" osm)
    (princ)
  )  
  (if (not ssm) (setq ssm 130))
  (if refss
    (progn
      (repeat (setq i (sslength refss))
        (vla-highlight (vlax-ename->vla-object (ssname refss (setq i (1- i)))) :vlax-true)
      )
      (setq prmlst (mapcar '(lambda (x) (SSMCaseList ssm x)) '(1 2 4 8 16 32 64 128)))
      (setq reflen (sslength refss))
      ;------------------검사용------------------------
      (princ "\n유사설정은 ")
      (princ "'객체유형' ")
      (if (nth 0 prmlst) (princ "'색상' "))
      (if (nth 1 prmlst) (princ "'도면층' "))
      (if (nth 2 prmlst) (princ "'선종류' "))
      (if (nth 3 prmlst) (princ "'선 유형 축척' "))
      (if (nth 4 prmlst) (princ "'선가중치' "))
      (if (nth 5 prmlst) (princ "'플롯스타일' "))
      (if (nth 6 prmlst) (princ "'객체스타일' "))
      (if (nth 7 prmlst) (princ "'참조객체이름' "))
      (princ "입니다.")
      ;------------------검사용------------------------
      (setq i 0)
      (setq reflst nil)
      (setq lst0 nil)
      (setq lstlst nil)
      (repeat reflen
        (setq reflst (SimilarDatList (ssname refss i) prmlst))
        (setq ref0 (car reflst))
        (if (not (member reflst lstlst))
          (setq lstlst (cons reflst lstlst))
        )
        (if (not (member ref0 lst0))
          (setq lst0 (cons ref0 lst0))
        )
        (setq i (1+ i))
      ); repeat 종료
      (princ "\n영역을 지정해주세요")
      (setvar "OSMODE" 0)
      (setq p1 (getpoint "\n한쪽 코너 지정(두번째 코너가 왼쪽이면 걸친객체도 선택함) :")) 
      (setq p2 (getcorner p1 "\n반대쪽 코너 지정 :"))
      (setvar "OSMODE" osm)
      (setq theta (getvar "VIEWTWIST"))
      (if (zerop (getvar "VIEWTWIST"))
        (if (zerop (getvar "WORLDUCS"))
          (progn
            (setq p1 (trans p1 1 0))
            (setq p2 (trans p2 1 0))
            (if (> (car p2) (car p1)) (setq wc "W") (setq wc "C"))
            (setq vtxlst (list p1 (list (car p1) (cadr p2)) p2 (list (car p2) (cadr p1))))
            (setq vtxlst (TransVtxlst vtxlst 0 1))
          )
          (progn
            (if (> (car p2) (car p1)) (setq wc "W") (setq wc "C"))
            (setq vtxlst (list p1 (list (car p1) (cadr p2)) p2 (list (car p2) (cadr p1))))
          )   
        )
        (if (zerop (getvar "WORLDUCS"))
          (progn
            (setq p1 (trans p1 1 2))
            (setq p2 (trans p2 1 2))
            (if (> (car p2) (car p1)) (setq wc "W") (setq wc "C"))
            (setq vtxlst (list p1 (list (car p1) (cadr p2)) p2 (list (car p2) (cadr p1))))
            (setq vtxlst (TransVtxlst vtxlst 2 1))
          )
          (progn
            (setq p1 (trans p1 0 2))
            (setq p2 (trans p2 0 2))
            (if (> (car p2) (car p1)) (setq wc "W") (setq wc "C"))
            (setq vtxlst (list p1 (list (car p1) (cadr p2)) p2 (list (car p2) (cadr p1))))
            (setq vtxlst (TransVtxlst vtxlst 2 0))
          )   
        )
      )
      (setq i 0)
      (setq ssss (ssadd))
      (repeat (length lst0)
        (if (= wc "W")
          (setq ents (ssget "WP" 
                            vtxlst
                            (list (cons 0 (nth i lst0)))
                     )
          )
          (setq ents (ssget "CP" 
                            vtxlst
                            (list (cons 0 (nth i lst0)))
                     )
          )
        )
        (if ents
          (progn
            (setq j 0)
            (if (= ssm 0)
              (ssadd ents ssss)
              (repeat (sslength ents)
                (setq ent (ssname ents j))
                (setq entlst (SimilarDatList ent prmlst))
                (if (member entlst lstlst)
                  (ssadd ent ssss)
                )
                (setq j (1+ j)) 
              ); repeat 종료
            )   
          )
        )
        (setq i (1+ i))
      ); repeat 종료
      (repeat (setq i (sslength refss))
        (vla-highlight (vlax-ename->vla-object (ssname refss (setq i (1- i)))) :vlax-false)
      )
      (setq refss nil)
      (repeat (setq i (sslength ssss))
        (vla-highlight (vlax-ename->vla-object (ssname ssss (setq i (1- i)))) :vlax-true)
      )
      (sssetfirst nil ssss)
      (princ (strcat "\n영역 내에서 객체 " (itoa (sslength ssss)) "개 유사선택 완료!"))
    ); progn 종료
  ); if 종료
  (princ)
); defun 종료