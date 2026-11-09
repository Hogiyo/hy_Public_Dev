;=====================================================
;  RLO 메이크투디레이어정리
;  만든이 김호영 (@hogiyo95)

;  라이노에서 메이크투디로 가져온 도면층에서
;  이름 앞의 "$Visible$Curves$"를 뗍니다.

;  제작: 2024.10.10
;=====================================================
;-----------------------------------------------------
; 보조함수설정
;-----------------------------------------------------
; 함수 OriginNameofLayer
(defun OriginNameofLayer (LAYnm / pos)
  (setq pos (vl-string-search "$Visible$Curves$" LAYnm))
  (while pos
    (setq LAYnm (substr LAYnm (+ pos 17)))
    (setq pos (vl-string-search "$Visible$Curves$" LAYnm))
  )
  LAYnm
);defun 종료

;-----------------------------------------------------
; RLO 메인명령어설정
;-----------------------------------------------------
(defun c:RLO (/ cmd *error* bndlaylst vlaLAY chkLAY LAYnm newLAYnm num meori)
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
      (if (vl-string-search "Make2D$Visible$Curves$" LAYnm)
        (setq bndlaylst (cons LAYnm bndlaylst))
      )
    )
    (setq chkLAY (tblnext "LAYER"))
  )
  (setq bndlaylst (reverse bndlaylst))
  (setq num 0)
  
  (foreach yoso bndlaylst
    (setq newLAYnm (OriginNameofLayer yoso))
    (setq vlaLAY (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))))
    (if (tblsearch "LAYER" newLAYnm)
      (command "_-LAYMRG" "N" yoso "" "N" newLAYnm "Y")
      (vla-put-Name (vla-item vlaLAY yoso) newLAYnm)
    )
    (setq num (1+ num))
  )

  (princ (strcat "\n짜잔! 메이크투디된 레이어 " (itoa num) "개 정리완료"))
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ)
);defun 종료
