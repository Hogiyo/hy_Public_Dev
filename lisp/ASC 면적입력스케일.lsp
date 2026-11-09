;=====================================================
;  ASC 면적입력스케일조정
;  만든이 김호영 (@hogiyo95)

;  Area SCale
;  객체선택 후, 바꿀면적을 제곱미터단위로 입력
;  스케일변경 기준점을 정하면 자동으로 스케일변경
;  'ASC'를 입력하면 작동합니다.

;  제작: 2023.11.09
;=====================================================

(defun c:ASC (/ *error* cmd ent kind nowAA newAA mzscl bp)
  (setq ent nil)
  (while (not ent)
    (setq ent (car (entsel "\n스케일을 조정할 객체를 선택해주세요")))
    (setq kind (cdr (assoc 0 (entget ent))))
    (if (and (/= "LWPOLYLINE" kind) 
             (/= "POLYLINE" kind) 
             (/= "REGION" kind) 
             (/= "CIRCLE" kind)
             (/= "ELLIPSE" kind)
             (/= "HATCH" kind)
             (/= "SPLINE" kind)
        )
      (progn
        (princ "\n면적을 갖지 않는 객체입니다.")
        (setq ent nil)
      )
    )
  )
  
  (setq cmd (getvar 'CMDECHO))
  (setvar 'CMDECHO 0)
  (command "UNDO" "BE")

  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (redraw ent 4)
    (setvar 'CMDECHO 0)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (princ)
  )
  
  (if ent 
    (progn 
      (redraw ent 3)
      (command "AREA" "E" ent)
      (setvar 'CMDECHO 1)      
      (setq nowAA (/ (float (getvar "AREA")) 1000000.0)) 
      (setq newAA (getreal (strcat "\n<현재면적 " (rtos nowAA 2 4) "헤베\n바꿀면적은 몇헤베죠? : "))) 
      (if newAA 
        (progn 
          (setq mzscl (sqrt (/ newAA  (float nowAA)))) 
          (setq bp (getpoint "\n 스케일변경 기준점은 어디인가요!! : ")) 
          (setvar 'CMDECHO 0)
          (if bp (command "SCALE" ent "" bp mzscl))
        );progn 종료
      );if newAA 종료
    );progn 종료
    (princ "\n객체를 선택해주세요")
  );if ent 종료
  
  (redraw ent 4)
  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)  
  (princ "\n변경완료")
  (princ)
);defun 종료