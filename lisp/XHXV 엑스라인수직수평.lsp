;=====================================================
;  XHXV 엑스라인수직수평
;  만든이 김호영 (@hogiyo95)

;  수직과 수평 엑스라인을 그려주는 단축키입니다.
;  XH: 수평엑스라인
;  XV: 수직엑스라인
;  XA: 기타각도 엑스라인

;  제작: 2024.05.16
;=====================================================
(defun c:XH (/ pnt)
  (setq pnt (getpoint "\n엑스선 배치"))
  (while pnt 
    (command "XLINE" "H" pnt "")
    (setq pnt (getpoint "\n엑스선 배치"))
  )
  (princ)
)

(defun c:XV (/ pnt)
  (setq pnt (getpoint "\n엑스선 배치"))
  (while pnt 
    (command "XLINE" "V" pnt "")
    (setq pnt (getpoint "\n엑스선 배치"))
  )
  (princ)
)

(defun c:XA (/ pnt1 pnt2 xang)
  (setq pnt1 (getpoint "\n엑스선 배치"))
  (if oldXA
    (progn
      (setq pnt2 (getpoint pnt1 (strcat "\n각도지정(미지정시 기존각도 사용)")))
      (if pnt2
        (progn
          (setq xang (angle pnt1 pnt2))
          (setq oldXA xang)
        )
        (setq xang oldXA)
      )
    )
    (progn
      (while (not pnt2) 
        (setq pnt2 (getpoint pnt1 "\n각도지정"))
      )
      (setq xang (angle pnt1 pnt2))
      (setq oldXA xang)
    )
  )
  (while pnt1
    (command "XLINE" "A" (angtos xang) pnt1 "")
    (setq pnt1 (getpoint "\n엑스선 배치"))
  )
  (princ)
)
(princ)
