;=====================================================
;  MGT 모든글꼴맑은고딕
;  만든이 김호영 (@hogiyo95)

;  현재 파일의 모든 스타일에 할당된 글꼴을
;  "맑은 고딕"으로 변경합니다.
;  깨진 글씨를 복구하는데에 효과적입니다.
;  블록 내부에 있는 깨진글씨도 변경됩니다.

;  제작: 2024.08.07
;=====================================================

;-----------------------------------------------------
; MGT 메인명령어설정
;-----------------------------------------------------
(defun c:MGT (/ cmd *error* doc chkstl stlnm nowtt count)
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
  
  (vl-load-com)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (setq count 0)
  (setq chkstl (tblnext "STYLE" T))
  (while chkstl
    (setq stlnm (cdr (assoc 2 chkstl)))
    (setq nowtt (cdr (assoc 3 chkstl)))
    ;(princ (strcat "\n스타일 '" stlnm "', 글꼴 '" nowtt "'"))
    (if (/= nowtt "malgun.ttf")
      (progn
        (command "-STYLE" stlnm "맑은 고딕" "" "" "" "" "")
        (setq count (1+ count))
      )
    )
    (setq chkstl (tblnext "STYLE"))
  )
  
  (if (zerop count)
    (princ "\n머쓱;; 글꼴을 바꿀만한 스타일이 없네유")
    (princ (strcat "\n빠밤! 스타일 " (itoa count) "개 \"맑은 고딕\"으로 변경완료."))
  )
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ)
);defun 종료