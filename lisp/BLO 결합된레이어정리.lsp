;=====================================================
;  BLO 결합된레이어정리
;  만든이 김호영 (@hogiyo95)

;  외부참조(XREF)를 결합하여 생성된 레이어들을
;  "$0$"뒷부분만 남기고 이름변경 및 통합합니다.
;  해당 레이어들에 대해 머릿말을 달 것인지
;  묻는 옵션을 추가하였습니다.

;  제작: 2024.08.01
;=====================================================
;-----------------------------------------------------
; 보조함수설정
;-----------------------------------------------------
; 함수 OriginNameofLayer
(defun OriginNameofLayer (LAYnm / pos)
  (setq pos (vl-string-search "$0$" LAYnm))
  (while pos
    (setq LAYnm (substr LAYnm (+ pos 4)))
    (setq pos (vl-string-search "$0$" LAYnm))
  )
  LAYnm
);defun 종료

;-----------------------------------------------------
; BLO 메인명령어설정
;-----------------------------------------------------
(defun C:BLO (/ cmd *error* bndlaylst vlaLAY chkLAY LAYnm newLAYnm num meori)
  (setq cmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (command "UNDO" "BE")
  
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*") 
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (if num
      (princ (strcat "\n짜잔! 결합된 레이어 " (itoa num) "개 정리완료"))
    )
    (princ)
  ); 에러대응 함수설정

  (setq bndlaylst nil)
  (setq vlaLAY (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))))
  (setq chkLAY (tblnext "LAYER" T))
  (while chkLAY
    (setq LAYnm (cdr (assoc 2 chkLAY)))
    (if (/= LAYnm (getvar "CLAYER"))
      (if (vl-string-search "$0$" LAYnm)
        (setq bndlaylst (cons LAYnm bndlaylst))
      )
    )
    (setq chkLAY (tblnext "LAYER"))
  )
  (setq bndlaylst (reverse bndlaylst))
  (setq num 0)
  
  
  (setq meori (getstring "\n머릿말을 지어주세요(미입력 가능):"))
  
  (foreach yoso bndlaylst
    (setq newLAYnm (strcat meori (OriginNameofLayer yoso)))
    (setq vlaLAY (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))))
    (if (tblsearch "LAYER" newLAYnm)
      (command "_-LAYMRG" "N" yoso "" "N" newLAYnm "Y")
      (vla-put-Name (vla-item vlaLAY yoso) newLAYnm)
    )
    (setq num (1+ num))
  )

  (princ (strcat "\n짜잔! 결합된 레이어 " (itoa num) "개 정리완료"))
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ)
);defun 종료
