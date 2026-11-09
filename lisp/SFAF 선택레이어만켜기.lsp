;=====================================================
;  SFAF 선택레이어만켜기
;  만든이 김호영 (@hogiyo95)

;  SF 선택레이어만 켜기
;  선택한 객체들의 레이어를 제외하고 모두 끕니다.
;  복수의 객체를 선택가능합니다.
;  AF 레이어켜짐상태 원상복구
;  'SF'를 실행하기 이전의 레이어켜짐상태로 복구합니다.
;  이전상태를 기억하지 못할 시, 모든 레이어를 켭니다.
;  고전리습의 기능을 개선하였습니다.

;  제작: 2024.05.29
;=====================================================
;-----------------------------------------------------
; SF 메인명령어설정
;-----------------------------------------------------
(defun c:SF (/ cmd *error* entss i vlaLAY chkLAY LAYnm laylst ename lay)
  (setq cmd (getvar "cmdecho"))
  (setvar "cmdecho" 0)
  (setq entss (ssget))
  (command "UNDO" "BE")
  
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (princ)
  )
  
  (setq AFstat nil)
  (setq vlaLAY (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))))
  (setq chkLAY (tblnext "LAYER" T))
  (while chkLAY
    (setq LAYnm (cdr (assoc 2 chkLAY)))
    (if (= (vla-get-layeron (vla-item vlaLAY LAYnm)) :vlax-true)
      (setq AFstat (cons (list LAYnm T) AFstat))
      (setq AFstat (cons (list LAYnm nil) AFstat))
    )
    (setq chkLAY (tblnext "LAYER")) 
  )
  (setq AFstat (cons (getvar 'CLAYER) (reverse AFstat)))

  (setq i 0)
  (setq laylst nil)
  (repeat (sslength entss)
    (setq ename (ssname entss i))
    (setq lay (cdr (assoc 8 (entget ename))))
    (if laylst
      (if (not (member lay laylst))
        (setq laylst (cons lay laylst))
      )
      (setq laylst (list lay))
    )
    (setq i (1+ i))
  )
  (if (not (member (getvar 'CLAYER) laylst))
    (setvar 'CLAYER (car laylst))
  )

  (command "-layer" "off" "*" "N" "")
  (foreach yoso laylst
    (command "-layer" "on" yoso "")
  )
  (command "UNDO" "E")
  (setvar "cmdecho" cmd)
  (princ "\n따라단! 선택받은 레이어만 켜기 완료!")
  (princ)
)
;-----------------------------------------------------
; AF 메인명령어설정
;-----------------------------------------------------
(defun c:AF (/ *error* cmd)
  (setq cmd (getvar "cmdecho"))
  (setvar "cmdecho" 0)
  (command "UNDO" "BE")
  
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (princ)
  )
  
  (command "-layer" "on" "*" "")
  (if AFstat
    (progn
      (setvar 'CLAYER (car AFstat))
      (foreach yoso (cdr AFstat)
        (if (not (cadr yoso)) 
          (command "-layer" "off" (car yoso) "")
        )
      )
      (setq AFstat nil)
      (princ "\n따라단! 'SF'이전 레이어상태 복구 성공!")
    )
    (princ "\n기억을 잃어버리는 바람에 모든 레이어를 켰어요")
  )
  (command "UNDO" "E")
  (setvar "cmdecho" cmd)
  (princ)
)