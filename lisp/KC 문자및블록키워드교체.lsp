;=====================================================
;  KC 문자및블록키워드교체
;  만든이 김호영 (@hogiyo95)

;  Keyword Change
;  선택한 객체중 문자, 여러줄문자,
;  속성정의블록에 대하여 키워드를
;  원하는 내용으로 교체합니다.

;  제작: 2025.01.08
;=====================================================
;-----------------------------------------------------
; 함수설정
;-----------------------------------------------------
;   함수01. LM:vl-getattributevalues
(defun LM:vl-getattributevalues ( blk )
    (mapcar '(lambda ( att ) (cons (vla-get-tagstring att) (vla-get-textstring att))) (vlax-invoke blk 'getattributes))
);함수01 defun 종료
;-----------------------------------------------------
;   함수02. LM:vl-setattributevalue
(defun LM:vl-setattributevalue ( blk tag val )
    (setq tag (strcase tag))
    (vl-some
       '(lambda ( att )
            (if (= tag (strcase (vla-get-tagstring att)))
                (progn (vla-put-textstring att val) val)
            )
        )
        (vlax-invoke blk 'getattributes)
    )
);함수02 defun 종료
;-----------------------------------------------------
; KC 메인명령어설정
;-----------------------------------------------------
(defun c:KC (/ *error* cmd KCss ss nowkw newkw i ent entdat kind
              dat01 new01 tmp01 vlaent attdatlst yoscar yoscdr newcdr tmpcdr)
  (setq cmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (command "UNDO" "BE")
  
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*") 
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setq KCss (cadr (sssetfirst nil KCss)))
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ)
  ); 에러대응 함수설정
  
  (vl-load-com)
  (setq KCss (ssadd))
  (princ "\n키워드를 교체할 대상선택")
  (setq ss (ssget))
  (if (not oldKC) 
    (setq oldKC "")
  )
  (setq nowkw (getstring (strcat "\n현재 키워드: <" oldKC ">")))
  (if (= nowkw "")
    (setq nowkw oldKC)
    (setq oldKC nowkw)
  )
  (setq newkw (getstring "\n바뀔 키워드:"))
  
  (setq i 0)
  (repeat (sslength ss)
    (setq ent (ssname ss i))
    (setq entdat (entget ent))
    (setq kind (cdr (assoc 0 entdat)))
    (cond
      ((= kind "TEXT") 
       (progn
         (setq dat01 (cdr (assoc 1 entdat)))
         (if dat01
           (progn
             (setq new01 (vl-string-subst newkw nowkw dat01))
             (if (/= dat01 new01)
               (progn
                 (setq tmp01 new01)
                 (setq new01 (vl-string-subst newkw nowkw tmp01))
                 (while (/= tmp01 new01)
                   (setq tmp01 new01)
                   (setq new01 (vl-string-subst newkw nowkw tmp01))
                 )
                 (setq entdat (subst (cons 1 new01) (cons 1 dat01) entdat))
                 (entmod entdat)
                 (ssadd ent KCss)
               )
             )
           )
         )
      ))
      ((= kind "MTEXT") 
       (progn
         (setq dat01 (cdr (assoc 1 entdat)))
         (if dat01
           (progn
             (setq new01 (vl-string-subst newkw nowkw dat01))
             (if (/= dat01 new01)
               (progn
                 (setq tmp01 new01)
                 (setq new01 (vl-string-subst newkw nowkw tmp01))
                 (while (/= tmp01 new01)
                   (setq tmp01 new01)
                   (setq new01 (vl-string-subst newkw nowkw tmp01))
                 )
                 (setq entdat (subst (cons 1 new01) (cons 1 dat01) entdat))
                 (entmod entdat)
                 (ssadd ent KCss)
               )
             )
           )
         )
      ))
      ((= kind "INSERT") 
       (progn
         (setq vlaent (vlax-ename->vla-object ent))
         (setq attdatlst (LM:vl-getattributevalues vlaent))
         (if attdatlst
           (foreach yoso attdatlst
             (setq yoscar (car yoso))
             (setq yoscdr (cdr yoso))
             (setq newcdr (vl-string-subst newkw nowkw yoscdr))
             (if (/= yoscdr newcdr)
               (progn
                 (setq tmpcdr newcdr)
                 (setq newcdr (vl-string-subst newkw nowkw tmpcdr))
                 (while (/= tmpcdr newcdr)
                   (setq tmpcdr newcdr)
                   (setq newcdr (vl-string-subst newkw nowkw tmpcdr))
                 )
                 (LM:vl-setattributevalue vlaent yoscar newcdr)
                 (ssadd ent KCss)
               )
             )
           )
         )
         (setq vlaent nil)
      ))
    )
    (setq i (1+ i))
  )
  (setq KCss (cadr (sssetfirst nil KCss)))
  (princ "\n키워드교체 완료")
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ)
);defun 종료