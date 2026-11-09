;=====================================================
; O0 나만의오스냅기본값(240108생성).lsp
; 만들수있도록만든이 김호영 (@hogiyo95)

; (user)의 오토캐드에서 작성한 파일이며,
; 명령어 O0입력을 통해 나만의 오스냅기본값으로 회귀합니다.
; 이 파일을 적용시, O0의 결과로 다음 값만 켜진상태가 됩니다.
; ( 끝점 기하중심 노드점 교차점 연장선 직교점 )

; 제작: 2024.01.08
;=====================================================

(defun c:O0 (/ now *error*)
  (setq now (getvar 'OSMODE))

  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar 'OSMODE now)
    (princ)
  )

  (setvar 'OSMODE 5289)
  (princ "\n귀하의 오스냅설정을 O0값으로 돌렸습니다.")
  (princ)
)
