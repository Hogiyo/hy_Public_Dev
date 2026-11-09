;=====================================================
;  FLD 동결된레이어강제삭제
;  만든이 김호영 (@hogiyo95)

;  Frozen Layer Delete
;  현재 도면파일에서 동결된 레이어를 확인하고,
;  해당 레이어들을 강제로 삭제합니다.
;  해당 레이어의 객체들도 같이 삭제됩니다.
;  도면에 설정된 블록 내에서도 객체가 삭제됩니다.
;  외부참조(XREF)에 종속된 레이어는 삭제되지 않습니다.

;  제작: 2024.05.15
;=====================================================

;-----------------------------------------------------
; FLD 메인명령어설정
;-----------------------------------------------------
(defun c:FLD (/ cmd *error* doc chkLAY LAYnm LAYstt
              dellst i delss item j delent delact vlaLAY count)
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
  
  
  (setq dellst nil)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (setq chkLAY (tblnext "LAYER" T))
  (while chkLAY
    (setq LAYnm (cdr (assoc 2 chkLAY)))
    (setq LAYstt (cdr (assoc 70 chkLAY)))
    (if (and (= 1 (rem LAYstt 2)) (zerop (logand LAYstt 16)))
      (setq dellst (cons LAYnm dellst))
    )
    (setq chkLAY (tblnext "LAYER"))  
  )
  (setq count 0)
  
  (setq i 0)
  (repeat (length dellst)
    (setq LAYnm (nth i dellst))
    (setq delss (ssget "X" (list (cons 8 LAYnm))))
    (if delss
      (progn
        (setq j 0)
        (repeat (sslength delss)
          (setq delent (ssname delss j))
          (entdel delent)
          (setq j (1+ j))
        )
      )
    )
    (setq vlaLAY (vla-get-Layers doc))
    (setq item (vla-item vlaLAY LAYnm))
    (if (= :vlax-true (vla-get-Lock item))
      (vla-put-Lock item :vlax-false)
    )
    (setq delact (vl-catch-all-apply 'vla-delete (list item)))
    (if (not (vl-catch-all-error-p delact))
      (setq count (1+ count))
      (progn
        ;;;;;;;;;;여기에요 여기!!!!!!!
        (setq delact (vl-catch-all-apply '(lambda (x) (command "-LAYDEL" "N" x "" "Y")) (list LAYnm)))
        ;;;;;;;;;;
        (if (not (vl-catch-all-error-p delact))
          (setq count (1+ count))
        )
      )
    )
    (setq i (1+ i))
  )

  (if (zerop count)
    (princ "\n머쓱;; 삭제가능한 레이어가 없네유")
    (princ (strcat "\n빠밤! 동결된 레이어 " (itoa count) "개 강제삭제 완료."))
  )
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ)
);defun 종료