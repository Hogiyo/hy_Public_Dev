;=====================================================
;  (X)LNM 키워드포함(XREF)레이어동결
;  만든이 김호영 (@hogiyo95)

;  LNM 키워드가 들어간 레이어 동결 및 해제
;  텍스트를 입력하여, 이름에 그 내용이 들어간
;  모든 레이어를 동결 또는 동결해제합니다.
;  텍스트는 쉼표(,)로 구분할 수 있으며,
;  쉼표 앞뒤의 순서에 맞게 내용을 모두 포함하는
;  레이어에 대해 작동하도록 하였습니다.

;  XLNM 키워드가 들어간 XREF레이어 동결 및 해제
;  텍스트를 입력하여, 이름에 그 내용이 들어간
;  모든 XREF레이어를 동결 또는 동결해제합니다.
;  텍스트는 쉼표(,)로 구분할 수 있으며,
;  쉼표 앞뒤의 순서에 맞게 내용을 모두 포함하는
;  레이어에 대해 작동하도록 하였습니다.

;  제작: 2024.03.12
;=====================================================
;-----------------------------------------------------
; 보조함수설정
;-----------------------------------------------------
; 함수 SplitString
(defun SplitString (str gubun / pos lst)
  (setq pos (vl-string-search gubun str))
  (setq lst nil)
  (while pos
    (setq lst (cons (substr str 1 pos) lst))
    (setq str (substr str (+ pos (strlen gubun) 1)))
    (setq pos (vl-string-search gubun str))
  )
  (setq lst (cons str lst))
  (reverse lst)
);defun 종료
;-----------------------------------------------------
; 함수 ClayerFRZCheck
(defun ClayerFRZCheck (wordlst / claynm i flag inja)
  (setq claynm (getvar "CLAYER"))
  (setq i 0)
  (setq flag T)
  (while (and flag (< i (length wordlst)))
    (setq inja (nth i wordlst))
    (setq flag (vl-string-search inja claynm))
    (if flag
      (setq claynm (substr claynm (+ flag 1)))
    )
    (setq i (1+ i))
  )
  flag
);defun 종료

;-----------------------------------------------------
; LNM 메인명령어설정
;-----------------------------------------------------
(defun C:LNM (/ cmd *error* word wordlst option kw
              vlaLAY chkLAY LAYnm i flag inja chknm)
  (setq cmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (command "UNDO" "BE")
  
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*") 
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ)
  ); 에러대응 함수설정
  
  (setq word (getstring "\n쉼표로 구분 시 순서도 반영합니다:"))
  (setq wordlst (SplitString word ","))
  (princ "\n")
  (princ wordlst)
  (if (not oldLNMkw) (setq oldLNMkw "F"))
  (setq option (strcat "\n어떻게 해드릴까요? [동결(F)/동결해제(T)] <" oldLNMkw ">:"))
  (setq kw (strcase (getstring option)))
  (if (not (or (= kw "F") (= kw "T")))
    (setq kw oldLNMkw)
  )
  (setq oldLNMkw kw)

  (setq vlaLAY (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))))
  (setq chkLAY (tblnext "LAYER" T))
  (while chkLAY
    (setq LAYnm (cdr (assoc 2 chkLAY)))
    (if (/= LAYnm (getvar "CLAYER"))
      (progn
        (setq chknm LAYnm)
        (setq i 0)
        (setq flag T)
        (while (and flag (< i (length wordlst)))
          (setq inja (nth i wordlst))
          (setq flag (vl-string-search inja chknm))
          (if flag
            (setq chknm (substr chknm (+ flag 1)))
          )
          (setq i (1+ i))
        )
        (if flag
          (cond
            ((= kw "F") (vla-put-Freeze (vla-item vlaLAY LAYnm) :vlax-true))
            ((= kw "T") (vla-put-Freeze (vla-item vlaLAY LAYnm) :vlax-false))
          )
        )
      )
    )

    (setq chkLAY (tblnext "LAYER"))
  )
  (cond 
    ((= kw "F") (setq kw "동결"))
    ((= kw "T") (progn (setq kw "동결해제") (command "REGEN")))
  )
  (princ (strcat "\n빠밤! \"" word "\"(이)가 포함된 레이어 " kw " 완료."))
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ)
);defun 종료
;-----------------------------------------------------
; XLNM 메인명령어설정
;-----------------------------------------------------
(defun C:XLNM (/ cmd *error* word wordlst option kw 
               vlaLAY chkLAY LAYnm i flag inja chknm)
  (setq cmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (command "UNDO" "BE")
  
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ)
  ); 에러대응 함수설정
  
  (setq word (getstring "\nXREF레이어 대상이며, 쉼표로 구분 시 순서도 반영합니다:"))
  (setq wordlst (SplitString word ","))
  (if (not oldLNMkw) (setq oldLNMkw "F"))
  (setq option (strcat "\n어떻게 해드릴까요? [동결(F)/동결해제(T)] <" oldLNMkw ">:"))
  (setq kw (strcase (getstring option)))
  (if (not (or (= kw "F") (= kw "T")))
    (setq kw oldLNMkw)
  )
  (setq oldLNMkw kw)
  (setq vlaLAY (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))))
  (setq chkLAY (tblnext "LAYER" T))
  (while chkLAY
    (setq LAYnm (cdr (assoc 2 chkLAY)))
    (setq chknm LAYnm)
    (setq i 0)
    (setq flag (vl-string-search "|" LAYnm))
    (while (and flag (< i (length wordlst)))
      (setq inja (nth i wordlst))
      (setq flag (vl-string-search inja chknm))
      (if flag
        (setq chknm (substr chknm (+ flag (strlen inja))))
      )
      (setq i (1+ i))
    )
    (if flag
      (cond
        ((= kw "F") (vla-put-Freeze (vla-item vlaLAY LAYnm) :vlax-true))
        ((= kw "T") (vla-put-Freeze (vla-item vlaLAY LAYnm) :vlax-false))
      )
    )
    (setq chkLAY (tblnext "LAYER"))
  )
  (cond 
    ((= kw "F") (setq kw "동결"))
    ((= kw "T") (progn (setq kw "동결해제") (command "REGEN")))
  )
  (princ (strcat "\n빠밤! \"" word "\"(이)가 포함된 XREF레이어 " kw " 완료."))
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ)
);defun 종료