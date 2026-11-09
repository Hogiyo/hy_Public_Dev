;=====================================================
;  ADR 각도등분광선발사
;  만든이 김호영 (@hogiyo95)

;  두 객체가 이루는 사이각을 등분한 광선을 발사합니다.
;  객체는 라인, 폴리라인, 원, 호를 인자로 받습니다.
;  라인과 폴리라인의 경우에는 두 번째 객체 미선택시,
;  360도를 등분합니다.

;  제작: 2024.03.02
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
;   함수04. GetVectorSaiGak 두 벡터 사이의 각도 반환
(defun GetVectorSaiGak (Vec1 Vec2 over /
                        x1 y1 x2 y2 ang1 ang2 saigak)
  (setq x1 (car Vec1))
  (setq y1 (cadr Vec1))
  (setq x2 (car Vec2))
  (setq y2 (cadr Vec2))
  (setq ang1 (angle (list 0 0) (list x1 y1)))
  ;(if (> ang1 pi)
  ;  (setq ang1 (- ang1 pi))
  ;)
  (setq ang2 (angle (list 0 0) (list x2 y2)))
  ;(if (> ang2 pi)
  ;  (setq ang2 (- ang2 pi))
  ;)
  (if (> (abs (- ang2 ang1)) pi)
    (if over
      (setq saigak (- ang2 ang1))
      (setq saigak (- (- ang2 ang1) (* 2 pi)))
    )
    (if over
      (setq saigak (- (- ang2 ang1) (* 2 pi)))
      (setq saigak (- ang2 ang1))
    )
  )
  saigak
);함수04 defun 종료
;-----------------------------------------------------
;   함수05. GetRotatedVector 지정각도(라디안)만큼 회전한 벡터반환
(defun GetRotatedVector (VecO theta / Ox Oy Rx Ry)
  (setq Ox (car VecO))
  (setq Oy (cadr VecO))
  (setq Rx (- (* Ox (cos theta)) (* Oy (sin theta))))
  (setq Ry (+ (* Ox (sin theta)) (* Oy (cos theta))))
  (list Rx Ry (caddr VecO))
);함수05 defun 종료

;-----------------------------------------------------
; ADR 명령어설정
;-----------------------------------------------------
(defun c:ADR (/ *error* cmd ent1 ent1pt entdat1 kind1 sp1 ep1 ptlist 
              ent2 ent2pt entdat2 kind2 sp2 ep2 option kw p0 pt dx dy
              over Vec1 Vec2 Veci theta i ADRnum ADRss ang1 ang2)
  (setq cmd (getvar 'CMDECHO))
  (setvar 'CMDECHO 0)
  (command "UNDO" "BE")
  
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (redraw (car ent1) 4)
    (if ent2 (redraw (car ent2) 4))
    (setvar 'CMDECHO 0)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (princ)
  )

  (setq flag nil)
  (setq ent1 nil)
  (setq ADRss (ssadd))
  (while (not ent1) 
    (while (not ent1) 
      (setq ent1 (nentsel "\n각을 등분할 객체를 골라주세요.(라인,폴리라인,원,호)"))
    )
    (setq ent1pt (cadr ent1))
    (setq entdat1 (entget (car ent1)))
    (setq kind1 (cdr (assoc 0 entdat1)))
    (cond
      ((= "LINE" kind1); 라인선택시
       (progn
         (setq sp1 (cdr (assoc 10 entdat1)))
         (setq ep1 (cdr (assoc 11 entdat1)))
      ))
      ((= "LWPOLYLINE" kind1); 폴리라인선택시
       (progn
         (setq ptlist nil)
         (foreach yoso entdat1
           (if (= (car yoso) 10)
             (setq ptlist (append ptlist (list (cdr yoso))))
           )
         )
         (if (= (length ptlist) 2)
           ; 폴리라인의 정점이 2개일 시
           (progn
             (setq sp1 (car ptlist))
             (setq ep1 (cadr ptlist))
           )
           ; 폴리라인의 정점이 3개 이상일 시
           (progn
             (if (Vlax-Curve-IsClosed (car ent1))
               (setq ptlist (RolyPoly ent1pt ptlist T))
               (setq ptlist (RolyPoly ent1pt ptlist nil))
             )
             (setq sp1 (car ptlist))
             (setq ep1 (cadr ptlist))
           )
         )
      ))
      ((= "CIRCLE" kind1); 원선택시
       (progn
         (setq p0 (cdr (assoc 10 entdat1)))
         (setq pt (list (car p0) (1+ (cadr p0)) (caddr p0)))
         (entmake (list
                    (cons 0 "RAY")
                    (cons 100 "AcDbEntity")
                    (cons 100 "AcDbRay")
                    (cons 10 p0)
                    (cons 11 (list 0 1 0))
                  )
         )
         (ssadd (entlast) ADRss)
         (setq flag T)
      ))
      ((= "ARC" kind1); 호선택시
       (progn
         (setq p0 (cdr (assoc 10 entdat1)))
         (setq ang1 (cdr (assoc 50 entdat1)))
         (setq ang2 (cdr (assoc 51 entdat1)))
         (if (> ang1 ang2)
           (setq ang2 (+ ang2 (* 2 pi)))
         )
         (setq theta (- ang2 ang1))
         (setq Vec1 (list (cos ang1) (sin ang1) (caddr p0)))
         (setq flag T)
      ))
      (T 
       (progn
         (princ "\n라인, 폴리라인, 원, 호 중에 선택해주세요")
         (setq ent1 nil)
      ))
    )
  )
  (redraw (car ent1) 3)
  (if (not flag)
    ; ent1이 원 또는 호가 아닐 시
    (progn
      (setq ent2 (nentsel "\n각을 이루는 객체를 골라주세요.(라인 또는 폴리라인)\n미선택시 360도를 등분"))
      (if ent2
        ; 객체선택시
        (progn
          (setq sp2 nil)
          (while (not sp2)
            (setq ent2pt (cadr ent2))
            (setq entdat2 (entget (car ent2)))
            (setq kind2 (cdr (assoc 0 entdat2)))
            (cond
              ((= "LINE" kind2); 라인선택시
               (progn
                 (setq sp2 (cdr (assoc 10 entdat2)))
                 (setq ep2 (cdr (assoc 11 entdat2)))
              ))
              ((= "LWPOLYLINE" kind2); 폴리라인선택시
               (progn
                 (setq ptlist nil)
                 (foreach yoso entdat2
                   (if (= (car yoso) 10)
                     (setq ptlist (append ptlist (list (cdr yoso))))
                   )
                 )
                 (if (= (length ptlist) 2)
                   ; 폴리라인의 정점이 2개일 시
                   (progn
                     (setq sp2 (car ptlist))
                     (setq ep2 (cadr ptlist))
                   )
                   ; 폴리라인의 정점이 3개 이상일 시
                   (progn
                     (if (Vlax-Curve-IsClosed (car ent2))
                       (setq ptlist (RolyPoly ent2pt ptlist T))
                       (setq ptlist (RolyPoly ent2pt ptlist nil))
                     )
                     (setq sp2 (car ptlist))
                     (setq ep2 (cadr ptlist))
                   )
                 )
              ))
              (T 
               (progn
                 (setq ent2 (nentsel "\n라인 또는 폴리라인이 아닌것같은뎁쇼?"))
                 (while (not ent2) (setq ent2 (nentsel "\n라인 또는 폴리라인을 선택해주세요")))
              ))
            )
          ); while 종료
          (redraw (car ent2) 3)
          (setq p0 (inters sp1 ep1 sp2 ep2 nil))
          (setq option "\n등분할 각이 180도를 넘나요? [예(Y)/아니오(N)] <N>:")
          (setq kw (strcase (getstring option)))
          (if (and (/= kw "Y") (/= kw "N"))
            (setq kw "N")
          )
          (if (= kw "Y") (setq over T) (setq over nil))
          (setq pt nil)
        )
        ; 객체 미선택시
        (if (= (car sp1) (car ep1))
          (progn
            (setq option "\n어느점 기준으로 각을 돌릴까요? [위쪽점(U)/아래쪽점(D)] <D>:")
            (setq kw (strcase (getstring option)))
            (setq p0 sp1)
            (if (and (/= kw "U") (/= kw "D"))
              (setq kw "D")
            )
            (if (= kw "D")
              (if (> (cadr sp1) (cadr ep1))
                (progn (setq p0 ep1) (setq pt sp1))
                (progn (setq p0 sp1) (setq pt ep1))
              )
              (if (> (cadr sp1) (cadr ep1))
                (progn (setq p0 sp1) (setq pt ep1))
                (progn (setq p0 ep1) (setq pt sp1))
              )
            )
          )
          (progn
            (setq option "\n어느점 기준으로 각을 돌릴까요? [왼쪽점(L)/오른쪽점(R)] <R>:")
            (setq kw (strcase (getstring option)))
            (setq p0 sp1)
            (if (and (/= kw "L") (/= kw "R"))
              (setq kw "R")
            )
            (if (= kw "R")
              (if (> (car sp1) (car ep1))
                (progn (setq p0 sp1) (setq pt ep1))
                (progn (setq p0 ep1) (setq pt sp1))
              )
              (if (> (car sp1) (car ep1))
                (progn (setq p0 ep1) (setq pt sp1))
                (progn (setq p0 sp1) (setq pt ep1))
              )
            )
          )
        )
      )
    )
  ); if flag 종료

  (if pt 
    (progn
      (setq dx (- (car pt) (car p0)))
      (setq dy (- (cadr pt) (cadr p0)))
      (setq Vec1 (list dx dy 0))
      (princ "\n")
      (princ Vec1)
      (setq theta (* 2 pi))
    )
    (if (not flag)
      (progn
        (if (eq sp1 p0)
          (progn
            (setq dx (- (car ep1) (car p0)))
            (setq dy (- (cadr ep1) (cadr p0)))
          )
          (progn
            (setq dx (- (car sp1) (car p0)))
            (setq dy (- (cadr sp1) (cadr p0)))
          )
        )
        (setq Vec1 (list dx dy 0))
        (princ "\n")
        (princ Vec1)
        (if (eq sp2 p0)
          (progn
            (setq dx (- (car ep2) (car p0)))
            (setq dy (- (cadr ep2) (cadr p0)))
          )
          (progn
            (setq dx (- (car sp2) (car p0)))
            (setq dy (- (cadr sp2) (cadr p0)))
          )
        )
        (setq Vec2 (list dx dy 0))
        (princ "\n")
        (princ Vec2)
        (setq theta (GetVectorSaiGak Vec1 Vec2 over))
        (princ "\n")
        (princ theta)
      )
    )

  )
  (setq i 0)
  (setq ADRnum nil)
  (while (not ADRnum) 
    (setq ADRnum (getint "\n구간 분할 수 <2이상의 정수>:"))
    (if ADRnum 
      (if (< ADRnum 2) (setq ADRnum nil))
    )
  )
  (repeat (1- ADRnum)
    (setq i (1+ i))
    (setq Veci (GetRotatedVector Vec1 (* theta (/ i (float ADRnum)))))
    (princ "\n")
    (princ i)
    (princ "\n")
    (princ (/ i (float ADRnum)))
    (princ "\n")
    (princ Veci)
    (entmake (list
               (cons 0 "RAY")
               (cons 100 "AcDbEntity")
               (cons 100 "AcDbRay")
               (cons 10 p0)
               (cons 11 Veci)
             )
    )
    (ssadd (entlast) ADRss)
  )

  (redraw (car ent1) 4)
  (if ent2 (redraw (car ent2) 4))
  (setq ADRss (cadr (sssetfirst nil ADRss)))
  (setvar 'CMDECHO 0)
  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)
  (princ (strcat "\n짜잔~ 사이각을 " (itoa ADRnum) "등분한 광선 대령이요!"))
  (princ)   
); defun 종료
