;=====================================================
;  U7U6 사용자좌표계(UCS)개선
;  만든이 김호영 (@hogiyo95)

;  U7 사용자좌표계(UCS)개선
;    라인 또는 폴리라인객체를 선택받습니다.
;    Z축을 기준으로만 회전하여 평면을 유지합니다.
;    정북이 좌우 45도를 넘어가지 않도록 하여,
;    보편적인 건축평면에서 사용 가능토록 설정하였습니다.
;    설정된 값은 자동으로 저장되어, 새로 설정하지 않는 한
;    U6명령을 통해 계속해서 사용 가능합니다.
;    객체를 선택하지 않고 엔터를 누르면, WCS로 돌아갑니다.

;  U6 기설정 사용자좌표계(UCS)로 변환

;  요약
;  U7-객체선택: 객체기준 UCS설정
;  U7-엔터: WCS컴백
;  U6: 아까 U7로 설정했던 UCS

;  제작: 2024.01.14
;=====================================================
;-----------------------------------------------------
; 보조함수설정
;-----------------------------------------------------
;   함수01. P2Pdist 점과점사이의거리 구하기
(defun P2Pdist (x0 y0 xp yp)
  (sqrt (+ (expt (- xp x0) 2) (expt (- yp y0) 2)))
);함수01 defun 종료
;-----------------------------------------------------
;   함수02. P2Ldist 점과직선사이의거리 구하기
(defun P2Ldist (x0 y0 x1 y1 x2 y2 / giulgi sangsu xp yp dist)
  (setq giulgi (/ (- y2 y1) (- x2 x1)))
  (setq sangsu (- y1 (* giulgi x1)))
  (cond
    ((= giulgi 1)
     (progn
       (setq xp (/ (- (+ x0 y0) sangsu) 2))
       (setq yp (+ sangsu xp))
       (setq dist (P2Pdist x0 y0 xp yp))
     ))
    ((= giulgi 0)
     (progn
       (setq xp (+ x0 sangsu))
       (setq yp sangsu)
       (setq dist (abs (- yp y0)))
     ))
    ((= giulgi -1)
     (progn
       (setq xp (/ (+ (- x0 y0) sangsu) 2))
       (setq yp (- sangsu xp))
       (setq dist (P2Pdist x0 y0 xp yp))
     ))
    (T
     (progn
       (setq xp (/ (+ x0 (* giulgi (- y0 sangsu))) (1+ (expt giulgi 2))))
       (setq yp (+ (* giulgi xp) sangsu))
       (setq dist (P2Pdist x0 y0 xp yp))
     ))    
  )
  dist
);함수02 defun 종료
;-----------------------------------------------------
;   함수03. RolyPoly 폴리라인의 어느 선분에 점이 위치하는지 확인
(defun RolyPoly (upt ptlist CloP / pt1 pt2 i dist sdist spt ept)
  (setq pt2 (car ptlist))
  (if CloP
    (setq ptlist (append ptlist (list pt2)))
  )
  (setq i 0)
  (setq sdist 1e308)
  (repeat (1- (length ptlist))
    (setq i (1+ i))
    (setq pt1 pt2)
    (setq pt2 (nth i ptlist))
    (if (= (car pt1) (car pt2))
      (setq dist (abs (- (car upt) (car pt1))))
      (setq dist (P2Ldist (car upt) (cadr upt) (car pt1) (cadr pt1) (car pt2) (cadr pt2)))
    )
    (if (< dist sdist)
      (progn
        (setq sdist dist)
        (setq spt pt1)
        (setq ept pt2)
      )
    )
  )
  (list spt ept)
);함수03 defun 종료
;-----------------------------------------------------
;   함수04. GetPolyVtx 폴리선의 정점리스트 획득
(defun GetPolyVtx (EntLst / VLst)
  (setq VLst nil)
  (foreach yoso EntLst
    (if (= (car yoso) 10)
      (setq VLst (cons (cdr yoso) VLst))
    )
  )
  (reverse VLst)
);함수04 defun 종료
;-----------------------------------------------------
; U7 명령어설정
;-----------------------------------------------------
(defun c:U7 (/ *error* cmd uent upt ulist utype pt1 pt2 dx dy dd 
             dpoint ptlist clay vlalay claylck delent)
  (setq cmd (getvar 'CMDECHO))
  (setvar 'CMDECHO 0)
  (command "UNDO" "BE")
  (setq delent nil)
  (setq clay (getvar "CLAYER"))
  (setq claylck nil)
  
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if delent (command-s "ERASE" delent ""))
    (if claylck
      (vla-put-lock (vla-item vlaLAY clay) :vlax-true)
    )
    (setvar 'CMDECHO 0)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (princ)
  )
  (if (= (getvar 'WORLDUCS) 0)
    (command "UCS" "W")
  )
  (setq uent (nentsel "\nUCS를 설정할 객체를 골라주세요.(라인 또는 폴리라인)\n미선택시 WCS로 복귀"))
  (if uent
    ; 객체선택시
    (progn
      (while (not pt1)
        (setq upt (cadr uent))
        (setq ulist (entget (car uent)))
        (setq utype (cdr (assoc 0 ulist)))
        (cond
          ((= "LINE" utype); 라인선택시
           (progn
             (setq pt1 (cdr (assoc 10 ulist)))
             (setq pt2 (cdr (assoc 11 ulist)))
          ))
          ((= "LWPOLYLINE" utype); 폴리라인선택시
           (progn
             (setq ptlist nil)
             (setq ptlist (GetPolyVtx ulist))
             (if (= (length ptlist) 2)
               ; 폴리라인의 정점이 2개일 시
               (progn
                 (setq pt1 (car ptlist))
                 (setq pt2 (cadr ptlist))
               )
               ; 폴리라인의 정점이 3개 이상일 시
               (progn
                 (if (= 1 (cdr (assoc 70 ulist)))
                   (setq ptlist (RolyPoly upt ptlist T))
                   (setq ptlist (RolyPoly upt ptlist nil))
                 )
                 (setq pt1 (car ptlist))
                 (setq pt2 (cadr ptlist))
               )
             )
          ))
          (T 
           (progn
             (setq uent (nentsel "\n라인 또는 폴리라인이 아닌것같은뎁쇼?"))
             (while (not uent) (setq uent (nentsel "\n라인 또는 폴리라인을 선택해주세요")))
          ))
        )
      )
      (setq dx (- (car pt2) (car pt1)))
      (setq dy (- (cadr pt2) (cadr pt1)))
      (setq dd nil)
      (if (< (abs dx) (abs dy)) 
        (progn
          (setq dd dy)
          (setq dy (- dx))
          (setq dx dd)
        )
      )
      (if (< dx 0) 
        (progn
          (setq dx (- dx))
          (setq dy (- dy))
        )
      )
      (setq dpoint (list dx dy))
      (setq vlaLAY (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))))
      (if (= (vla-get-lock (vla-item vlaLAY clay)) :vlax-true)
        (progn
          (setq claylck T)
          (vla-put-lock (vla-item vlaLAY clay) :vlax-false)
        )
        (setq claylck nil)
      )
      (entmake (list (cons 0 "LINE") (cons 10 (list 0 0)) (cons 11 dpoint)))
      (setq delent (entlast))
      (setvar 'CMDECHO 0)
      (command "UCS" (list 0 0) dpoint "")
      (if (= (getvar "PRODUCT") "ZWCAD")
        (if (tblsearch "UCS" "U6SET")
          (command "UCS" "S" "U6SET" "Y")
          (command "UCS" "S" "U6SET")
        )
        (if (tblsearch "UCS" "U6SET")
          (command "UCS" "NA" "S" "U6SET" "Y")
          (command "UCS" "NA" "S" "U6SET")
        )
      )

      (command "ERASE" delent "")
      (setq delent nil)
      (if claylck
        (vla-put-lock (vla-item vlaLAY clay) :vlax-true)
      )
      (command "UNDO" "E")
      (setvar 'CMDECHO cmd)
      (princ "\n사용자좌표계로 변경했고, 이 값은 'U6'명령으로 사용가능합니다.")
      (princ)      
    )
    ; 객체 미선택시
    (progn
      (setvar 'CMDECHO 0)
      (command "UNDO" "E")
      (setvar 'CMDECHO cmd)
      (princ "\n기본값 WCS로 복구하였읍니다.")
      (princ)
    )
  )
); defun 종료

;-----------------------------------------------------
; U6 명령어설정
;-----------------------------------------------------
(defun c:U6 (/ *error* cmd)
  (setq cmd (getvar 'CMDECHO))
  (setvar 'CMDECHO 0)
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar 'CMDECHO cmd)
    (princ)
  )
  (if (tblsearch "UCS" "U6SET")
    (progn
      (if (= (getvar "PRODUCT") "ZWCAD") 
        (command "UCS" "R" "U6SET")
        (command "UCS" "NA" "R" "U6SET")
      )
      (princ "\n저장된 UCS값으로 변경!")
    )
    (princ "\nU7을 통해 사용자좌표계를 한 번 설정해주세요")
  )
  (setvar 'CMDECHO cmd)
  (princ)
); defun 종료
(princ)