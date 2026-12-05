;=====================================================
;  TSC 문자행간조절
;  만든이 김호영 (@hogiyo95)

;  Text Space Control
;  단일행문자의 행간을 조절합니다.
;  어떤 각도로 돌아가있건 상관없이 작동하며,
;  문자각도의 수직방향으로 지정행간에 따라 정렬합니다.

;  제작: 2024.03.29
;=====================================================

;-----------------------------------------------------
; 함수설정
;-----------------------------------------------------
;   함수01. SaigapCheck
(defun SaigapCheck (target bnd1 bnd2)
  (or (< bnd1 target bnd2)
      (> bnd1 target bnd2)
  )
);함수01 defun 종료

;-----------------------------------------------------
;   함수02. ArrTxtSpaceY
(defun ArrTxtSpaceY (lstw50 txtsp inja / newlst i txtlst pnt Xbase txtdat)
  (setq newlst nil)
  (setq i 0)
  (repeat (length lstw50)
    (setq txtlst (nth i lstw50))
    (if (and (zerop (nth 4 txtlst)) (zerop (nth 5 txtlst)))
      (setq pnt (nth 2 txtlst))
      (setq pnt (nth 3 txtlst))
    )
    (setq txtlst (list pnt (car txtlst)))
    (setq newlst (cons txtlst newlst))
    (setq i (1+ i))
  )
  (if inja 
    (setq newlst (vl-sort newlst '(lambda (a b) (< (car (car a)) (car (car b))))))
    (setq newlst (vl-sort newlst '(lambda (a b) (> (car (car a)) (car (car b))))))
  )
  ;(setq stnd72 (caddr (car newlst)))
  ;(setq stnd73 (last (car newlst)))
  (setq Xbase (car (car (car newlst))))
  (setq i 1)
  (repeat (1- (length newlst))
    (if inja 
      (setq Xbase (+ Xbase txtsp))
      (setq Xbase (- Xbase txtsp))
    )
    (setq txtdat (entget (cadr (nth i newlst))))
    (if (and (zerop (cdr (assoc 72 txtdat))) (zerop (cdr (assoc 73 txtdat))))
      (progn
        (setq pnt (cdr (assoc 10 txtdat)))
        (setq pnt (list Xbase (cadr pnt) (caddr pnt)))
        (entmod (subst (cons 10 pnt) (assoc 10 txtdat) txtdat))
      )
      (progn
        (setq pnt (cdr (assoc 11 txtdat)))
        (setq pnt (list Xbase (cadr pnt) (caddr pnt)))
        (entmod (subst (cons 11 pnt) (assoc 11 txtdat) txtdat))
      )
    )
    (setq i (1+ i))
  )
);함수02 defun 종료
;-----------------------------------------------------
;   함수03. ArrTxtSpaceX
(defun ArrTxtSpaceX (lstw50 txtsp inja / newlst i txtlst pnt Ybase txtdat)
  (setq newlst nil)
  (setq i 0)
  (repeat (length lstw50)
    (setq txtlst (nth i lstw50))
    (if (and (zerop (nth 4 txtlst)) (zerop (nth 5 txtlst)))
      (setq pnt (nth 2 txtlst))
      (setq pnt (nth 3 txtlst))
    )
    (setq txtlst (list pnt (car txtlst)))
    (setq newlst (cons txtlst newlst))
    (setq i (1+ i))
  )
  (if inja 
    (setq newlst (vl-sort newlst '(lambda (a b) (> (cadr (car a)) (cadr (car b))))))
    (setq newlst (vl-sort newlst '(lambda (a b) (< (cadr (car a)) (cadr (car b))))))
  )
  (setq Ybase (cadr (car (car newlst))))
  (setq i 1)
  (repeat (1- (length newlst))
    (if inja 
      (setq Ybase (- Ybase txtsp))
      (setq Ybase (+ Ybase txtsp))
    )
    (setq txtdat (entget (cadr (nth i newlst))))
    (if (and (zerop (cdr (assoc 72 txtdat))) (zerop (cdr (assoc 73 txtdat))))
      (progn
        (setq pnt (cdr (assoc 10 txtdat)))
        (setq pnt (list (car pnt) Ybase (caddr pnt)))
        (entmod (subst (cons 10 pnt) (assoc 10 txtdat) txtdat))
      )
      (progn
        (setq pnt (cdr (assoc 11 txtdat)))
        (setq pnt (list (car pnt) Ybase (caddr pnt)))
        (entmod (subst (cons 11 pnt) (assoc 11 txtdat) txtdat))
      )
    )
    (setq i (1+ i))
  )
);함수03 defun 종료
;-----------------------------------------------------
;   함수04. ArrTxtSpaceAng
(defun ArrTxtSpaceAng (lstw50 txtsp inja / ang giulgi sangsu 
                       txtlst newlst pnt delta persang gyoX gyoY)
  (setq newlst nil)
  (setq txtlst (car lstw50))
  (if (and (zerop (nth 4 txtlst)) (zerop (nth 5 txtlst)))
    (setq pnt (nth 2 txtlst))
    (setq pnt (nth 3 txtlst))
  )
  (setq ang (cadr txtlst))
  (if (> ang pi) (setq ang (- ang (* 2 pi))))
  (setq giulgi (/ (float (sin ang)) (cos ang)))
  
  (setq txtlst (list pnt (car txtlst)))
  (setq newlst (cons txtlst newlst))
  
  (setq i 1)
  (repeat (1- (length lstw50))
    (setq txtlst (nth i lstw50))
    (if (and (zerop (nth 4 txtlst)) (zerop (nth 5 txtlst)))
      (setq pnt (nth 2 txtlst))
      (setq pnt (nth 3 txtlst))
    )
    (setq txtlst (list pnt (car txtlst)))
    (setq newlst (cons txtlst newlst))
    (setq i (1+ i))
  )
  (if inja 
    (setq newlst (vl-sort newlst 
                          '(lambda (a b) (> 
                                           (- (cadr (car a)) (* giulgi (car (car a)))) 
                                           (- (cadr (car b)) (* giulgi (car (car b))))
                                         )
                           )
                 )
    )
    (setq newlst (vl-sort newlst 
                          '(lambda (a b) (< 
                                           (- (cadr (car a)) (* giulgi (car (car a)))) 
                                           (- (cadr (car b)) (* giulgi (car (car b))))
                                         )
                           )
                 )
    )
  )
  (setq pnt (car (car newlst)))
  (setq sangsu (- (cadr pnt) (* giulgi (car pnt))))
  (if inja
    (setq delta (- (* txtsp (sqrt (+ 1 (expt giulgi 2))))))
    (setq delta (* txtsp (sqrt (+ 1 (expt giulgi 2)))))
  )
  (setq i 1)
  (repeat (1- (length newlst))
    (setq sangsu (+ sangsu delta))
    (setq txtdat (entget (cadr (nth i newlst))))
    (if (and (zerop (cdr (assoc 72 txtdat))) (zerop (cdr (assoc 73 txtdat))))
      (progn
        (setq pnt (cdr (assoc 10 txtdat)))
        (setq persang (+ (cadr pnt) (/ (float (car pnt)) giulgi)))
        (setq gyoX (/ (float (- persang sangsu)) (+ giulgi (/ 1 (float giulgi)))))
        (setq gyoY (+ sangsu (* giulgi gyoX)))
        (setq pnt (list gyoX gyoY (caddr pnt)))
        (entmod (subst (cons 10 pnt) (assoc 10 txtdat) txtdat))
      )
      (progn
        (setq pnt (cdr (assoc 11 txtdat)))
        (setq persang (+ (cadr pnt) (/ (float (car pnt)) giulgi)))
        (setq gyoX (/ (float (- persang sangsu)) (+ giulgi (/ 1 (float giulgi)))))
        (setq gyoY (+ sangsu (* giulgi gyoX)))
        (setq pnt (list gyoX gyoY (caddr pnt)))
        (entmod (subst (cons 11 pnt) (assoc 11 txtdat) txtdat))
      )
    )
    (setq i (1+ i))
  )
);함수04 defun 종료
;-----------------------------------------------------
; TSC 명령어설정
;-----------------------------------------------------
(defun c:TSC (/ *error* cmd ents entlen tdatlst ent entdat 
              now50 now10 now11 now72 now73 lst50 len50 chkd50 
              txtsp yoslst tdat i)
  (princ "\n단일행문자 행간조절명령 접수!")
  (setq ents (ssget))
  (setq entlen (sslength ents))
  (setq cmd (getvar 'CMDECHO))
  
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar 'CMDECHO 0)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (princ)
  )
  
  (setvar 'CMDECHO 0)
  (command "UNDO" "BE")
  (setq tdatlst nil)
  (setq i 0)
  (repeat entlen
    (setq ent (ssname ents i))
    (setq entdat (entget ent))
    (if (= "TEXT" (cdr (assoc 0 entdat)))
      (progn
        (setq now50 (cdr (assoc 50 entdat)));문자 회전
        (setq now10 (cdr (assoc 10 entdat)));문자 정렬점좌표(기본)
        (setq now11 (cdr (assoc 11 entdat)));문자 정렬점좌표
        (setq now72 (cdr (assoc 72 entdat)));문자 수평자리맞추기유형
        (setq now73 (cdr (assoc 73 entdat)));문자 수직자리맞추기유형
        (setq tdatlst (cons (list ent now50 now10 now11 now72 now73) tdatlst))
      )
    )
    (setq i (1+ i))
  )
  (if tdatlst
    (progn
      (setq lst50 (mapcar 'cadr tdatlst))
      (setq len50 (length lst50))
      (setq chkd50 nil)
      (foreach yoso lst50
        (if (> (- len50 (length (vl-remove yoso lst50))) 1)
          (if (not (member yoso chkd50))
            (setq chkd50 (cons yoso chkd50))
          )
        )
      )
      (if chkd50
        (progn
          (if (not TSCtxt) (setq TSCtxt (cdr (assoc 40 entdat))))
          (setq txtsp (getreal (strcat "\n행간 입력 <" (rtos TSCtxt 2 2) ">:"))) 
          (if (not txtsp) 
            (setq txtsp TSCtxt)
            (setq TSCtxt txtsp)
          )
        )
        (progn
          (princ "\n행간조절할 건덕지가 없습니다!")
          (exit)
        )
      )
    )
    (progn
      (princ "\n행간조절할 건덕지가 없습니다!")
      (exit)
    )
  )
  
  (foreach yoso chkd50
    (setq yoslst nil)
    (setq i 0)
    (repeat (length tdatlst)
      (setq tdat (nth i tdatlst))
      (if (= (cadr tdat) yoso)
        (setq yoslst (cons tdat yoslst))
      )
      (setq i (1+ i))
    )
    (cond
      ((= yoso 0) (ArrTxtSpaceX yoslst txtsp T))
      ((= yoso (/ pi 2)) (ArrTxtSpaceY yoslst txtsp T))
      ((= yoso pi) (ArrTxtSpaceX yoslst txtsp nil))
      ((= yoso (* (/ pi 2) 3)) (ArrTxtSpaceY yoslst txtsp nil))
      ((SaigapCheck yoso (/ pi 2) (* (/ pi 2) 3)) (ArrTxtSpaceAng yoslst txtsp nil))
      (T (ArrTxtSpaceAng yoslst txtsp T))
    )
    
  )

  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)
  (princ "\n빠밤! 단일행문자 행간조절완료!")
  (princ)
); defun 종료
