;=====================================================
;  C1 이동및복사사시리즈
;  만든이 김호영 (@hogiyo95)

;  C1 제자리 복사
;  M2C 중심점 기준으로 이동
;  C2C 중심점 기준으로 복사

;  제작: 2025.01.07
;=====================================================
;-----------------------------------------------------
; C1 메인명령어설정
;-----------------------------------------------------
(defun c:C1(/ ents)
  (setq ents (ssget))
  (command "_.COPY" ents "" (list 0 0) (list 0 0))
  (princ)
)
;-----------------------------------------------------
; NC 메인명령어설정
;-----------------------------------------------------
(defun c:NC(/ *error* ss nentdat nent mat4x4 entl ent i)
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*") 
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if ss
      (progn
        (setq i 0)
        (repeat (sslength ss)
          (setq ent (ssname ss i))
          (redraw ent 4)
          (setq i (1+ i))
        )
      )
    )
    (princ)
  ); 에러대응 함수설정
  (setq ss (ssadd))
  (setq nentdat (nentselp "\n고립된 객체선택!"))
  (while nentdat
    (setq nent (car nentdat))
    (setq mat4x4 (caddr nentdat))
    (if mat4x4
      (setq mat4x4 (vlax-tmatrix mat4x4))
      (setq mat4x4 nil)
    )
    (command "_.NCOPY" nent "" "D" (list 0 0))
    (setq entl (entlast))
    (ssadd entl ss)
    (if mat4x4
      (progn
        (setq obj (vlax-ename->vla-object entl))
        (vla-TransformBy obj mat4x4)
      )
    )
    (redraw entl 3)
    (setq nentdat nil)
    (setq nentdat (nentselp "\n고립된 객체선택!"))
  )
  (setq i 0)
  (repeat (sslength ss)
    (setq ent (ssname ss i))
    (redraw ent 4)
    (setq i (1+ i))
  )
  (sssetfirst nil ss)
  (princ) 
)
;-----------------------------------------------------
; M2C 메인명령어설정
;-----------------------------------------------------
(defun c:M2C (/ ents pnt1 pnt1a pnt1b pnt2 pnt2a pnt2b)
  (setq ents (ssget))
  (setq pnt1a nil)
  (while (not pnt1a)
    (setq pnt1a (getpoint "\n기존기준점1"))
  )
  (setq pnt1b (getpoint pnt1a "\n기존기준점2 (미선택시 1적용)"))
  (if pnt1b
    (setq pnt1 (list (/ (+ (car pnt1a) (car pnt1b)) (float 2)) 
                     (/ (+ (cadr pnt1a) (cadr pnt1b)) (float 2))
               )
    )
    (setq pnt1 pnt1a)
  )
  (setq pnt2a nil)
  (while (not pnt2a)
    (setq pnt2a (getpoint "\n이동기준점1"))
  )
  (setq pnt2b (getpoint pnt2a "\n이동기준점2 (미선택시 1적용)"))
  (if pnt2b
    (setq pnt2 (list (/ (+ (car pnt2a) (car pnt2b)) (float 2)) 
                     (/ (+ (cadr pnt2a) (cadr pnt2b)) (float 2))
               )
    )
    (setq pnt2 pnt2a)
  )
  (command "_.MOVE" ents "" pnt1 pnt2)
  (princ)
)
;-----------------------------------------------------
; C2C 메인명령어설정
;-----------------------------------------------------
(defun c:C2C (/ ents pnt1 pnt1a pnt1b pnt2 pnt2a pnt2b)
  (setq ents (ssget))
  (setq pnt1a nil)
  (while (not pnt1a)
    (setq pnt1a (getpoint "\n기존기준점1"))
  )
  (setq pnt1b (getpoint pnt1a "\n기존기준점2 (미선택시 1적용)"))
  (if pnt1b
    (setq pnt1 (list (/ (+ (car pnt1a) (car pnt1b)) (float 2)) 
                     (/ (+ (cadr pnt1a) (cadr pnt1b)) (float 2))
               )
    )
    (setq pnt1 pnt1a)
  )
  (setq pnt2a nil)
  (while (not pnt2a)
    (setq pnt2a (getpoint "\n복사기준점1"))
  )
  (setq pnt2b (getpoint pnt2a "\n복사기준점2 (미선택시 1적용)"))
  (if pnt2b
    (setq pnt2 (list (/ (+ (car pnt2a) (car pnt2b)) (float 2)) 
                     (/ (+ (cadr pnt2a) (cadr pnt2b)) (float 2))
               )
    )
    (setq pnt2 pnt2a)
  )
  (command "_.COPY" ents "" pnt1 pnt2)
  (princ)
)
(princ)