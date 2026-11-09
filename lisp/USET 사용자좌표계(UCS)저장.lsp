;=====================================================
;  USET 사용자좌표계(UCS)저장
;  만든이 김호영 (@hogiyo95)

;  USET 사용자좌표계(UCS)저장
;    라인 또는 폴리라인객체를 선택받습니다.
;    Z축을 기준으로만 회전하여 평면을 유지합니다.
;    정북이 좌우 45도를 넘어가지 않도록 하여,
;    보편적인 건축평면에서 사용 가능토록 설정하였습니다.
;    5개의 UCS를 저장할 수 있으며,
;    각각 U1~U5명령으로 변환가능합니다.

;  U1 기설정 사용자좌표계(UCS) 1번으로 변환
;  U2 기설정 사용자좌표계(UCS) 2번으로 변환
;  U3 기설정 사용자좌표계(UCS) 3번으로 변환
;  U4 기설정 사용자좌표계(UCS) 4번으로 변환
;  U5 기설정 사용자좌표계(UCS) 5번으로 변환

;  제작: 2024.02.15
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
; USET 명령어설정
;-----------------------------------------------------
(defun c:USET (/ *error* cmd uent upt ulist utype pt1 pt2 dx dy dd dpoint 
               ptlist svop svkw ynop ynkw clay vlalay claylck delent mycad)
  (setq cmd (getvar 'CMDECHO))
  (setvar 'CMDECHO 0)
  (command "UNDO" "BE")
  (setq delent nil)
  (setq clay (getvar "CLAYER"))
  (setq claylck nil)
  (setq mycad (getvar "PRODUCT"))
  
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
  (setq uent (nentsel "\nUCS를 설정할 객체를 골라주세요.(라인 또는 폴리라인)"))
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
      (command "ERASE" delent "")
      (setq delent nil)
      (if claylck
        (vla-put-lock (vla-item vlaLAY clay) :vlax-true)
      )
      (setq svop "\n몇 번으로 저장할까요? [U1(1)/U2(2)/U3(3)/U4(4)/U5(5)] <1/2/3/4/5>:")
      (setq svkw (getstring svop))
      (while (not (or (= svkw "1") (= svkw "2") (= svkw "3") (= svkw "4") (= svkw "5")))
        (setq svop "\n다음 중에서 선택해주세요? [(1)/(2)/(3)/(4)/(5)] <1/2/3/4/5>:")
        (setq svkw (getstring svop))
      )
      (cond
        ((= svkw "1")
          (if (tblsearch "UCS" "U1SET")
            (progn
              (setq ynop "\n이미 할당된 값이 있는데, 덮어쓸까요? [예(Y)/아니오(N)] <Y/N>:")
              (setq ynkw (strcase (getstring ynop)))
              (while (not (or (= ynkw "Y") (= ynkw "N")))
                (setq ynop "\n이미 할당된 값이 있는데, 덮어쓸까요? [예(Y)/아니오(N)] <Y/N>:")
                (setq ynkw (strcase (getstring ynop)))
              )
              (if (= ynkw "Y") 
                (if (= mycad "ZWCAD") 
                  (command "UCS" "S" "U1SET" "Y")
                  (command "UCS" "NA" "S" "U1SET" "Y")
                )
                (progn
                  (princ "\n오케이, 보류합니다. WCS복귀")
                  ;(command "UCS" "W")
                )
              )
            )
            (progn
              (if (= mycad "ZWCAD")
                (command "UCS" "S" "U1SET")
                (command "UCS" "NA" "S" "U1SET")
              )
              (princ "\n사용자좌표계로 변경했고, 'U1'명령으로 사용가능합니다.")
            )
        ))
        ((= svkw "2")
          (if (tblsearch "UCS" "U2SET")
            (progn
              (setq ynop "\n이미 할당된 값이 있는데, 덮어쓸까요? [예(Y)/아니오(N)] <Y/N>:")
              (setq ynkw (strcase (getstring ynop)))
              (while (not (or (= ynkw "Y") (= ynkw "N")))
                (setq ynop "\n이미 할당된 값이 있는데, 덮어쓸까요? [예(Y)/아니오(N)] <Y/N>:")
                (setq ynkw (strcase (getstring ynop)))
              )
              (if (= ynkw "Y") 
                (if (= mycad "ZWCAD")
                  (command "UCS" "S" "U2SET" "Y")
                  (command "UCS" "NA" "S" "U2SET" "Y")
                )
                (progn
                  (princ "\n오케이, 보류합니다. WCS복귀")
                  ;(command "UCS" "W")
                )
              )
            )
            (progn
              (if (= mycad "ZWCAD")
                (command "UCS" "S" "U2SET")
                (command "UCS" "NA" "S" "U2SET")
              )
              (princ "\n사용자좌표계로 변경했고, 'U2'명령으로 사용가능합니다.")
            )
        ))
        ((= svkw "3")
          (if (tblsearch "UCS" "U3SET")
            (progn
              (setq ynop "\n이미 할당된 값이 있는데, 덮어쓸까요? [예(Y)/아니오(N)] <Y/N>:")
              (setq ynkw (strcase (getstring ynop)))
              (while (not (or (= ynkw "Y") (= ynkw "N")))
                (setq ynop "\n이미 할당된 값이 있는데, 덮어쓸까요? [예(Y)/아니오(N)] <Y/N>:")
                (setq ynkw (strcase (getstring ynop)))
              )
              (if (= ynkw "Y") 
                (if (= mycad "ZWCAD")
                  (command "UCS" "S" "U3SET" "Y")
                  (command "UCS" "NA" "S" "U3SET" "Y")
                )
                (progn
                  (princ "\n오케이, 보류합니다. WCS복귀")
                  ;(command "UCS" "W")
                )
              )
            )
            (progn
              (if (= mycad "ZWCAD")
                (command "UCS" "S" "U3SET")
                (command "UCS" "NA" "S" "U3SET")
              )
              (princ "\n사용자좌표계로 변경했고, 'U3'명령으로 사용가능합니다.")
            )
        ))
        ((= svkw "4")
          (if (tblsearch "UCS" "U4SET")
            (progn
              (setq ynop "\n이미 할당된 값이 있는데, 덮어쓸까요? [예(Y)/아니오(N)] <Y/N>:")
              (setq ynkw (strcase (getstring ynop)))
              (while (not (or (= ynkw "Y") (= ynkw "N")))
                (setq ynop "\n이미 할당된 값이 있는데, 덮어쓸까요? [예(Y)/아니오(N)] <Y/N>:")
                (setq ynkw (strcase (getstring ynop)))
              )
              (if (= ynkw "Y") 
                (if (= mycad "ZWCAD")
                  (command "UCS" "S" "U4SET" "Y")
                  (command "UCS" "NA" "S" "U4SET" "Y")
                )
                (progn
                  (princ "\n오케이, 보류합니다. WCS복귀")
                  ;(command "UCS" "W")
                )
              )
            )
            (progn
              (if (= mycad "ZWCAD")
                (command "UCS" "S" "U4SET")
                (command "UCS" "NA" "S" "U4SET")
              )
              (princ "\n사용자좌표계로 변경했고, 'U4'명령으로 사용가능합니다.")
            )
        ))
        ((= svkw "5")
          (if (tblsearch "UCS" "U5SET")
            (progn
              (setq ynop "\n이미 할당된 값이 있는데, 덮어쓸까요? [예(Y)/아니오(N)] <Y/N>:")
              (setq ynkw (strcase (getstring ynop)))
              (while (not (or (= ynkw "Y") (= ynkw "N")))
                (setq ynop "\n이미 할당된 값이 있는데, 덮어쓸까요? [예(Y)/아니오(N)] <Y/N>:")
                (setq ynkw (strcase (getstring ynop)))
              )
              (if (= ynkw "Y") 
                (if (= mycad "ZWCAD")
                  (command "UCS" "S" "U5SET" "Y")
                  (command "UCS" "NA" "S" "U5SET" "Y")
                )
                (progn
                  (princ "\n오케이, 보류합니다. WCS복귀")
                  ;(command "UCS" "W")
                )
              )
            )
            (progn
              (if (= mycad "ZWCAD")
                (command "UCS" "S" "U5SET")
                (command "UCS" "NA" "S" "U5SET")
              )
              (princ "\n사용자좌표계로 변경했고, 'U5'명령으로 사용가능합니다.")
            )
        ))
      )
    )
    ; 객체 미선택시
    (princ "\n선택한 객체가 없습니다.")
  )
  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)  
  (princ)
); defun 종료

;-----------------------------------------------------
; U1 명령어설정
;-----------------------------------------------------
(defun c:U1 (/ *error* cmd)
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
  (if (tblsearch "UCS" "U1SET")
    (progn
      (if (= (getvar "PRODUCT") "ZWCAD")
        (command "UCS" "R" "U1SET")
        (command "UCS" "NA" "R" "U1SET")
      )
      (princ "\n저장된 UCS값 1번으로 변경!")
    )
    (princ "\nUSET을 통해 사용자좌표계를 한 번 설정해주세요")
  )
  (setvar 'CMDECHO cmd)
  (princ)
); defun 종료
;-----------------------------------------------------
; U2 명령어설정
;-----------------------------------------------------
(defun c:U2 (/ *error* cmd)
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
  (if (tblsearch "UCS" "U2SET")
    (progn
      (if (= (getvar "PRODUCT") "ZWCAD")
        (command "UCS" "R" "U2SET")
        (command "UCS" "NA" "R" "U2SET")
      )
      (princ "\n저장된 UCS값 2번으로 변경!")
    )
    (princ "\nUSET을 통해 사용자좌표계를 한 번 설정해주세요")
  )
  (setvar 'CMDECHO cmd)
  (princ)
); defun 종료
;-----------------------------------------------------
; U3 명령어설정
;-----------------------------------------------------
(defun c:U3 (/ *error* cmd)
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
  (if (tblsearch "UCS" "U3SET")
    (progn
      (if (= (getvar "PRODUCT") "ZWCAD")
        (command "UCS" "R" "U3SET")
        (command "UCS" "NA" "R" "U3SET")
      )
      (princ "\n저장된 UCS값 3번으로 변경!")
    )
    (princ "\nUSET을 통해 사용자좌표계를 한 번 설정해주세요")
  )
  (setvar 'CMDECHO cmd)
  (princ)
); defun 종료
;-----------------------------------------------------
; U3 명령어설정
;-----------------------------------------------------
(defun c:U4 (/ *error* cmd)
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
  (if (tblsearch "UCS" "U4SET")
    (progn
      (if (= (getvar "PRODUCT") "ZWCAD")
        (command "UCS" "R" "U4SET")
        (command "UCS" "NA" "R" "U4SET")
      )
      (princ "\n저장된 UCS값 4번으로 변경!")
    )
    (princ "\nUSET을 통해 사용자좌표계를 한 번 설정해주세요")
  )
  (setvar 'CMDECHO cmd)
  (princ)
); defun 종료
;-----------------------------------------------------
; U5 명령어설정
;-----------------------------------------------------
(defun c:U5 (/ *error* cmd)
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
  (if (tblsearch "UCS" "U5SET")
    (progn
      (if (= (getvar "PRODUCT") "ZWCAD")
        (command "UCS" "R" "U5SET")
        (command "UCS" "NA" "R" "U5SET")
      )
      (princ "\n저장된 UCS값 5번으로 변경!")
    )
    (princ "\nUSET을 통해 사용자좌표계를 한 번 설정해주세요")
  )
  (setvar 'CMDECHO cmd)
  (princ)
); defun 종료
(princ)