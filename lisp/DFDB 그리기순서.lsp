;=====================================================
;  DFDB 그리기순서리습
;  만든이 김호영 (@hogiyo95)

;  기존의 '객체선택 > Draworder > 맨앞 맨뒤로'를
;  '객체선택 > DF DB'로 대체하는 리습입니다
;  Draworder Front
;  Draworder Back

;  제작: 2023.10.17
;=====================================================

(defun c:DF (/ ent1)
  (setq ent1 (ssget))
  (command "draworder" ent1 "" "f")
  (princ)
)

(defun c:DB (/ ent1)
  (setq ent1 (ssget))
  (command "draworder" ent1 "" "b")
  (princ)
)