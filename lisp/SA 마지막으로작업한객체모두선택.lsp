;=====================================================
;  SA 마지막으로작업한객체모두선택
;  만든이 김호영 (@hogiyo95)

; 마지막으로 선택했던 객체와
; 마지막 명령으로 생성된 객체를 모두 선택합니다.
; 따라서 마지막 명령에서 선택객체가 없었다면,
; 그 이전에 선택했던 객체가 같이 선택될 수 있으니
; 사용에 유의하시기 바랍니다.

;  제작: 2024.01.30
;=====================================================
;-----------------------------------------------------
; 명령환경설정
;-----------------------------------------------------
(vl-load-com)

(defun PutLWflgL (RACobj RACprm)
  (setq *LWflg1* *LWflg2*)
  (if (and (/= (strcase (car RACprm)) "(C:SA)") 
          (/= (strcase (car RACprm)) "(C:SA`)")
      )
    (progn
      (setq *LWflg2* (entlast))
      (if (eq *LWflg1* *LWflg2*)
        (setq *LWflg1* nil)
      )
    )
  )
); defun 종료

(defun PutLWflgC (RACobj RACprm)
  (setq *LWflg1* *LWflg2*)
  (setq *LWflg2* (entlast))
  (if (eq *LWflg1* *LWflg2*)
    (setq *LWflg1* nil)
  )
); defun 종료

(if (not *LWflg2*) (setq *LWflg2* (entlast)))

(vlr-lisp-reactor nil 
  '((:vlr-lispwillstart . PutLWflgL))
)

(vlr-command-reactor nil
  '((:vlr-commandwillstart . PutLWflgC))
)

(princ)
;-----------------------------------------------------
; 메인명령어설정
;-----------------------------------------------------
(defun c:SA (/ ss entP)
  (setq ss (ssget "P"))
  (if (not ss) (setq ss (ssadd)))
  (if *LWflg1*
    (while (entnext *LWflg1*)
      (setq entP (entnext *LWflg1*))
      (ssadd entP ss)
      (setq *LWflg1* entP)
    )
  )
  (setq *LWflg1* nil)
  (princ "\n따라단! 마지막으로 작업한 객체 모두 선택완료")
  (setq ss (cadr (sssetfirst nil ss)))
  (princ)
); defun 종료
(defun c:SA` (/ ss entP)
  (setq ss nil)
  (setq ss (ssadd))
  (if *LWflg1*
    (while (entnext *LWflg1*)
      (setq entP (entnext *LWflg1*))
      (ssadd entP ss)
      (setq *LWflg1* entP)
    )
  )
  (setq *LWflg1* nil)
  (princ "\n따라단! 마지막으로 생성된 객체 모두 선택완료")
  (setq ss (cadr (sssetfirst nil ss)))
  (princ)
); defun 종료