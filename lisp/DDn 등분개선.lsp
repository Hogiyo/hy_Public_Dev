;=====================================================
;  DDn 등분리습
;  만든이 김호영 (@hogiyo95)
;  기존의 'Divide > 객체선택 > n'을
;  '객체선택 > DD > n'으로 대체하는 리습입니다
;  3~6등분은 따로 DD3, DD4, DD5, DD6을 명령어로 두어
;  '객체선택 > DDn'으로 등분이 가능합니다. 

;  제작: 2023.10.18
;=====================================================

(defun c:DD3 (/ ent)
  (setq ent (ssget))
  (if ent
      (command "_.DIVIDE" ent "3")
      (prompt "\n객체가 선택되지 아니하였습니다.")
  )
  (princ)
)

(defun c:DD4 (/ ent)
  (setq ent (ssget))
  (if ent
      (command "_.DIVIDE" ent "4")
      (prompt "\n객체가 선택되지 아니하였습니다.")
  )
  (princ)
)

(defun c:DD5 (/ ent)
  (setq ent (ssget))
  (if ent
      (command "_.DIVIDE" ent "5")
      (prompt "\n객체가 선택되지 아니하였습니다.")
  )
  (princ)
)

(defun c:DD6 (/ ent)
  (setq ent (ssget))
  (if ent
      (command "_.DIVIDE" ent "6")
      (prompt "\n객체가 선택되지 아니하였습니다.")
  )
  (princ)
)

(defun c:DD (/ num ent)
  (setq num (getint "\n몇등분 하시겠습니까: "))
  (setq ent (ssget))
  (if ent
      (command "_.DIVIDE" ent num)
      (prompt "\n객체가 선택되지 아니하였습니다.")
  )
  (princ)
)
