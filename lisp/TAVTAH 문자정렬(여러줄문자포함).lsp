;=====================================================
;  TAVTAH 문자정렬(여러줄문자포함)
;  만든이 김호영 (@hogiyo95)

;  1995년, 이석종 선생님의 TAV, TAH를 개선했습니다.
;  선택영역 안의 모든 TEXT, MTEXT에 대하여 작동합니다.

;  TAV 문자(여러줄문자포함) 세로정렬
;    Text Arrange Vertical
;    객체를 선택합니다
;    왼쪽, 가운데, 오른쪽 중 어디에 맞출지 고릅니다.
;    정렬의 기준이될 점을 선택합니다.
;    한번 선택한 옵션은 엔터만으로 계속 사용가능합니다.

;  TAH 문자(여러줄문자포함) 가로정렬
;    Text Arrange Holizontal
;    객체를 선택합니다
;    첫줄아래, 위, 가운데, 아래 중 어디에 맞출지 고릅니다.
;    정렬의 기준이될 점을 선택합니다.
;    한번 선택한 옵션은 엔터만으로 계속 사용가능합니다.

;  제작: 2024.01.26
;=====================================================
; 함수 GetTextARPoint
(defun GetTextARPlist (dat72 dat73 dat10 dat11 Apnt call kw
                       / dist11 new72 new73 new10 new11)
  (setq new72 dat72)
  (setq new73 dat73)
  (if (= call "TAV")
    (progn
      (cond
        ((= kw "L") 
         (if (or (= dat72 1) (= dat72 2) (= dat72 4))
           (setq new72 0)
         ))
        ((= kw "M")
         (if (or (= dat72 0) (= dat72 2) (= dat72 4))
           (setq new72 1)
         ))
        ((= kw "R")
         (if (or (= dat72 0) (= dat72 1) (= dat72 4))
           (setq new72 2)
         ))
      )
      (cond 
        ((= dat72 dat73 0)
         (progn
           (setq new10 (cons 10 (list Apnt (cadr dat10))))
           (setq new11 (cons 11 (list Apnt (cadr dat10))))
         ))
        ((or (= dat72 3) (= dat72 5))
         (progn
           (setq new72 dat72)
           (setq new73 dat73)
           (setq dist11 (- (car dat11) (car dat10)))
           (cond
             ((= kw "L")
              (progn
                (setq new10 (cons 10 (list Apnt (cadr dat10))))
                (setq new11 (cons 11 (list (+ Apnt dist11) (cadr dat11))))
              ))
             ((= kw "M")
              (progn
                (setq new10 (cons 10 (list (- Apnt (/ dist11 2)) (cadr dat10))))
                (setq new11 (cons 11 (list (+ Apnt (/ dist11 2)) (cadr dat11))))
              ))
             ((= kw "R")
              (progn
                (setq new10 (cons 10 (list (- Apnt dist11) (cadr dat10))))
                (setq new11 (cons 11 (list Apnt (cadr dat11))))
              ))
           )
         ))
        (T
         (progn
           (if (= dat72 4) (setq new73 2))
           (if (and (or (= dat72 0) (= dat72 1) (= dat72 2)) (= dat73 0) (= kw "L"))
             (progn
               (setq new10 (cons 10 (list Apnt (cadr dat10))))
               (setq new11 (cons 11 (list Apnt (cadr dat11))))
             )
             (progn
               (setq new10 nil)
               (setq new11 (cons 11 (list Apnt (cadr dat11))))
             )
           )
         ))
      )
    ); call이 TAV인 경우
    (progn
      (if (and (/= dat72 3) (/= dat72 5))
        (cond
          ((= kw "F") (setq new73 0))
          ((= kw "T") (setq new73 3))
          ((= kw "M") (setq new73 2))
          ((= kw "B") (setq new73 1))
        )
      )
      (cond
        ((= dat72 dat73 0)
         (progn
           (setq new10 (cons 10 (list (car dat10) Apnt)))
           (setq new11 (cons 11 (list (car dat10) Apnt)))
         ))
        ((or (= dat72 3) (= dat72 5))
         (cond
           ((= kw "F")
            (progn
              (setq new10 (cons 10 (list (car dat10) Apnt)))
              (setq new11 (cons 11 (list (car dat11) Apnt)))
            ))
           ((= kw "T")
            (progn
              (setq new10 (cons 10 (list (car dat10) (- Apnt call))))
              (setq new11 (cons 11 (list (car dat11) (- Apnt call))))
            ))
           ((= kw "M")
            (progn
              (setq new10 (cons 10 (list (car dat10) (- Apnt (/ call 2)))))
              (setq new11 (cons 11 (list (car dat11) (- Apnt (/ call 2)))))
            ))
           ((= kw "B")
            (progn
              (setq new72 2)
              (setq new73 1)
              (setq new10 (cons 10 (list (car dat10) Apnt)))
              (setq new11 (cons 11 (list (car dat11) Apnt)))
            ))
         ))
        (T
         (progn
           (if (= dat72 4) (setq new72 1))
           (setq new10 (cons 10 (list (car dat10) Apnt)))
           (setq new11 (cons 11 (list (car dat11) Apnt)))
         ))
      )      
    ); call이 TAH인 경우
  ); if 종료
  (list (cons 72 new72) (cons 73 new73) new10 new11)
); defun 종료
;-----------------------------------------------------
; 함수 GetMtextARPoint
(defun GetMtextARPoint (dat71 call kw / ARP)
  (if (= call "TAV")
    (cond
      ((= kw "L") 
       (cond
         ((member dat71 (list 1 4 7)) (setq ARP nil))
         ((member dat71 (list 2 5 8)) (setq ARP (- dat71 1)))
         ((member dat71 (list 3 6 9)) (setq ARP (- dat71 2)))
       ))
      ((= kw "M") 
       (cond
         ((member dat71 (list 1 4 7)) (setq ARP (+ dat71 1)))
         ((member dat71 (list 2 5 8)) (setq ARP nil))
         ((member dat71 (list 3 6 9)) (setq ARP (- dat71 1)))
       ))
      ((= kw "R") 
       (cond
         ((member dat71 (list 1 4 7)) (setq ARP (+ dat71 2)))
         ((member dat71 (list 2 5 8)) (setq ARP (+ dat71 1)))
         ((member dat71 (list 3 6 9)) (setq ARP nil))
       ))
    ); call이 TAV인 경우
    (cond
      ((or (= kw "T") (= kw "F"))
       (cond
         ((member dat71 (list 1 2 3)) (setq ARP nil))
         ((member dat71 (list 4 5 6)) (setq ARP (- dat71 3)))
         ((member dat71 (list 7 8 9)) (setq ARP (- dat71 6)))
       ))
      ((= kw "M") 
       (cond
         ((member dat71 (list 1 2 3)) (setq ARP (+ dat71 3)))
         ((member dat71 (list 4 5 6)) (setq ARP nil))
         ((member dat71 (list 7 8 9)) (setq ARP (- dat71 3)))
       ))
      ((= kw "B")
       (cond
         ((member dat71 (list 1 2 3)) (setq ARP (+ dat71 6)))
         ((member dat71 (list 4 5 6)) (setq ARP (+ dat71 3)))
         ((member dat71 (list 7 8 9)) (setq ARP nil))
       ))
    ); call이 TAH인 경우
  ); if 종료
  ARP
); defun 종료
;-----------------------------------------------------

;-----------------------------------------------------
; TAV 명령어설정
;-----------------------------------------------------
(defun c:TAV (/ *error* ents entlen cmd option kw xpnt 
              TGss i ent entdat kind now10 new10 now11 new11 
              now72 new72 now73 new73 now71 dat71)
  (setq ents (ssget))
  (setq entlen (sslength ents))
  (setq cmd (getvar 'CMDECHO))
  (setvar 'CMDECHO 0)
  (command "UNDO" "BE")
  
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if TGss
      (repeat (setq i (sslength TGss))
        (vla-highlight (vlax-ename->vla-object (ssname TGss (setq i (1- i)))) :vlax-false)
      )
    )
    (setvar 'CMDECHO 0)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (princ)
  )
  
  (if (not oldtav) (setq oldtav "L"))
  (setq option (strcat "\n어떻게 정렬해드릴깝쇼?[왼쪽(L)/가운데(M)/오른쪽(R)] <" oldtav ">:"))
  (setq kw (strcase (getstring option)))
  (if (and (/= kw "L") (/= kw "M") (/= kw "R"))
    (setq kw oldtav); oldtav는 전역변수
  )
  (setq oldtav kw)
  (setq xpnt (getpoint "\n어디다 맞춰드리죠?: "))
  
  (setq TGss (ssadd))
  (setq i 0)
  (repeat entlen
    (setq ent (ssname ents i))
    (setq entdat (entget ent))
    (setq kind (cdr (assoc 0 entdat)))
    (if (= kind "TEXT")
      (progn
        (vla-highlight (vlax-ename->vla-object ent) :vlax-true)
        (ssadd ent TGss)
        (setq now10 (assoc 10 entdat));문자 정렬점좌표(기본)
        (setq now11 (assoc 11 entdat));문자 정렬점좌표
        (setq now72 (assoc 72 entdat));문자 수평자리맞추기유형
        (setq now73 (assoc 73 entdat));문자 수직자리맞추기유형
        (setq ARPlst (GetTextARPlist (cdr now72) (cdr now73) (cdr now10) (cdr now11) (car xpnt) "TAV" kw))
        (princ ARPlst)
        (setq new72 (car ARPlst))
        (setq new73 (cadr ARPlst))
        (setq new10 (caddr ARPlst))
        (setq new11 (last ARPlst))
        (if (/= now72 new72) (setq entdat (subst new72 now72 entdat)))
        (if (/= now73 new73) (setq entdat (subst new73 now73 entdat)))
        (if new10 (setq entdat (subst new10 now10 entdat)))
        (if new11 (setq entdat (subst new11 now11 entdat)))
        (entmod entdat)
      ); progn 종료
      (if (= kind "MTEXT")
        (progn
          (vla-highlight (vlax-ename->vla-object ent) :vlax-true)
          (ssadd ent TGss)
          (setq now10 (assoc 10 entdat));여러줄문자 삽입점좌표
          (setq now71 (assoc 71 entdat));여러줄문자 부착점위치
          (setq new10 (cons 10 (list (car xpnt) (cadr (cdr now10)))))
          (setq dat71 (GetMtextARPoint (cdr now71) "TAV" kw))
          (setq entdat (subst new10 now10 entdat))
          (if dat71 (setq entdat (subst (cons 71 dat71) now71 entdat)))
          (entmod entdat)   
        ); progn 종료
      ); if 종료
    ); if 종료
    (setq i (1+ i))
  ); repeat 종료
  (repeat (setq i (sslength TGss))
    (vla-highlight (vlax-ename->vla-object (ssname TGss (setq i (1- i)))) :vlax-false)
  )
  (setq TGss nil)
  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)
  (princ "\n따라단! 문자 및 여러줄문자 수직정렬 완료!")
  (princ)
); defun 종료

;-----------------------------------------------------
; TAH 명령어설정
;-----------------------------------------------------
(defun c:TAH (/ *error* ents entlen cmd option kw ypnt w73 
              TGss i ent entdat kind now10 new10 now11 new11 
              now72 now73 new73 now71 dat71 dat40)
  (setq ents (ssget))
  (setq entlen (sslength ents))
  (setq cmd (getvar 'CMDECHO))
  (setvar 'CMDECHO 0)
  (command "UNDO" "BE")
  
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if TGss
      (repeat (setq i (sslength TGss))
        (vla-highlight (vlax-ename->vla-object (ssname TGss (setq i (1- i)))) :vlax-false)
      )
    )
    (setvar 'CMDECHO 0)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (princ)
  )
  
  (if (not oldtah) (setq oldtah "F"))
  (setq option (strcat "\n어떻게 정렬해드릴깝쇼?[첫줄아래(F)/위(T)/가운데(M)/아래(B)] <" oldtah ">:"))
  (setq kw (strcase (getstring option)))
  (if (and (/= kw "F") (/= kw "T") (/= kw "M") (/= kw "B"))
    (setq kw oldtah); oldtah는 전역변수
  )
  (setq oldtah kw)
  (setq ypnt (getpoint "\n어디다 맞춰드리죠?: "))
  
  (setq TGss (ssadd))
  (setq i 0)
  (repeat entlen
    (setq ent (ssname ents i))
    (setq entdat (entget ent))
    (setq kind (cdr (assoc 0 entdat)))
    (if (= kind "TEXT")
      (progn
        (vla-highlight (vlax-ename->vla-object ent) :vlax-true)
        (ssadd ent TGss)
        (setq now10 (assoc 10 entdat));문자 정렬점좌표(기본)
        (setq now11 (assoc 11 entdat));문자 정렬점좌표
        (setq now72 (assoc 72 entdat));문자 수평자리맞추기유형
        (setq now73 (assoc 73 entdat));문자 수직자리맞추기유형
        (setq dat40 (cdr (assoc 40 entdat)));문자 높이
        (setq ARPlst (GetTextARPlist (cdr now72) (cdr now73) (cdr now10) (cdr now11) (cadr ypnt) dat40 kw))
        (princ ARPlst)
        (setq new72 (car ARPlst))
        (setq new73 (cadr ARPlst))
        (setq new10 (caddr ARPlst))
        (setq new11 (last ARPlst))
        (if (/= now72 new72) (setq entdat (subst new72 now72 entdat)))
        (if (/= now73 new73) (setq entdat (subst new73 now73 entdat)))
        (if new10 (setq entdat (subst new10 now10 entdat)))
        (if new11 (setq entdat (subst new11 now11 entdat)))
        (entmod entdat)
      ); progn 종료
      (if (= kind "MTEXT")
        (progn
          (setq now10 (assoc 10 entdat));여러줄문자 삽입점좌표
          (setq now71 (assoc 71 entdat));여러줄문자 부착점위치
          (if (= kw "F")
            (progn
              (setq dat40 (cdr (assoc 40 entdat)));여러줄문자 행높이
              (setq new10 (cons 10 (list (car (cdr now10)) (+ (cadr ypnt) dat40))))
            )
            (setq new10 (cons 10 (list (car (cdr now10)) (cadr ypnt))))
          )
          (setq dat71 (GetMtextARPoint (cdr now71) "TAH" kw))
          (setq entdat (subst new10 now10 entdat))
          (if dat71 (setq entdat (subst (cons 71 dat71) now71 entdat)))
          (entmod entdat)
          (vla-highlight (vlax-ename->vla-object ent) :vlax-true)
          (ssadd ent TGss)
        ); progn 종료
      ); if 종료
    ); if 종료
    (setq i (1+ i))
  ); repeat 종료
  (repeat (setq i (sslength TGss))
    (vla-highlight (vlax-ename->vla-object (ssname TGss (setq i (1- i)))) :vlax-false)
  )
  (setq TGss nil)
  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)
  (princ "\n따라단! 문자 및 여러줄문자 수평정렬 완료!")
  (princ)
); defun 종료