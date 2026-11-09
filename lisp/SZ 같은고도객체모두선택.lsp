;=====================================================
;  SZ 같은고도객체모두선택
;  만든이 김호영 (@hogiyo95)

;  Select equal Z value entities
;  선택한객체와 같은고도의 같은 레이어에있는
;  폴리라인을 모두 선택합니다.
;  영역 안에서 'SZ'를 실행하는 'ASZ'명령도 포함시켰습니다.
;  오른쪽으로 그리는 영역은 내부객체만,
;  왼쪽으로 그리는 영역은 걸침객체까지
;  선택되도록 하였습니다.

;  제작: 2024.01.16
;=====================================================

;-----------------------------------------------------
; SZ 명령어설정
;-----------------------------------------------------
(defun c:SZ (/ refdat refent reflay refelv evss)
  (setq refent (entsel "\n해당 고도에 있는 객체를 선택해주세요"))
  (while (not refent)
    (setq refent (entsel "\n해당 고도에 있는 객체를 선택좀 해주세요"))
  )
  (setq refdat (entget (car refent)))
  (setq reflay (assoc 8 refdat))
  (setq refelv (assoc 38 refdat))
  (if (not refelv) 
    (progn
      (princ "\n해당 객체는 고도값이 없습니다.")
      (exit)
    )
  )
  (setq evss (ssget "A" (list (cons 0 "LWPOLYLINE") reflay refelv)))
  (sssetfirst nil evss)
);defun 종료

;-----------------------------------------------------
; ASZ 명령어설정
;-----------------------------------------------------
(defun c:ASZ (/ osm *error* refdat refent reflay refelv evss p1 p2 wc)
  (setq osm (getvar "OSMODE"))
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (redraw (car refent) 4)
    (setvar "OSMODE" osm)
    (princ)
  )  
  
  (setq refent (entsel "\n해당 고도에 있는 객체를 선택해주세요"))
  (while (not refent)
    (setq refent (entsel "\n해당 고도에 있는 객체를 선택좀 해주세요"))
  )
  (redraw (car refent) 3)
  (setq refdat (entget (car refent)))
  (setq reflay (assoc 8 refdat))
  (setq refelv (assoc 38 refdat))
  
  (princ "\n영역을 지정해주세요")
  (setvar "OSMODE" 0)
  (setq p1 (getpoint "\n한쪽 코너 지정(두번째 코너가 왼쪽이면 걸친객체도 선택함) :")) 
  (setq p2 (getcorner p1 "\n반대쪽 코너 지정 :"))
  (setvar "OSMODE" osm)
  (if (> (car p2) (car p1)) (setq wc "W") (setq wc "C"))
  (if (= wc "W")
    (setq evss (ssget "WP" 
                      (list p1 (list (car p1) (cadr p2)) p2 (list (car p2) (cadr p1))) 
                      (list (cons 0 "LWPOLYLINE") reflay refelv)
               )
    )
    (setq evss (ssget "CP" 
                      (list p1 (list (car p1) (cadr p2)) p2 (list (car p2) (cadr p1))) 
                      (list (cons 0 "LWPOLYLINE") reflay refelv)
               )
    )
  )
  (sssetfirst nil evss)
)