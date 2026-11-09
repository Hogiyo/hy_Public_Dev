;=====================================================
;  MTO(A) 여러줄문자중앙정렬
;  만든이 김호영 (@hogiyo95)

;  여러줄문자를 문자로 분해하지않고 진행합니다.
;  MTO 여러줄문자, 문자를 중앙에 정렬
;    (B) 직사각형의 중앙정렬
;    (A) 영역 내부점선택
;    (V) 점선택
;    계속 선택할 수 있으며 엔터로 종료합니다.
;    옵션의 초기값은 (B)로 설정하였습니다.

;  MTOA 여러줄문자, 문자를 일괄로 중앙정렬
;    선택영역 안의 모든 MTEXT, TEXT에 대하여 작동합니다.
;    각 객체가 속한 영역을 확인하여 그 중앙에 정렬합니다.
;    영역을 확인할 수 없는 경우, 명령창에서 확인가능합니다.

;  제작: 2024.01.16
;=====================================================
; 함수 GetMtextMidPoint
(defun GetMtextMidPoint (dat10 dat71 dat42 dat43 / dx dy xp yp)
  (if (= dat71 5)
    dat10
    (progn
      (setq dx (/ dat42 2))
      (setq dy (/ dat43 2))
      (cond
        ((member dat71 (list 1 4 7)) (setq xp (- (car dat10) dx)))
        ((member dat71 (list 2 5 8)) (setq xp (car dat10)))
        ((member dat71 (list 3 6 9)) (setq xp (+ (car dat10) dx)))
      )
      (cond
        ((member dat71 (list 1 2 3)) (setq yp (- (cadr dat10) dy)))
        ((member dat71 (list 4 5 6)) (setq yp (cadr dat10)))
        ((member dat71 (list 7 8 9)) (setq yp (+ (cadr dat10) dy)))
      )
      (list xp yp)
    )
  )
); defun 종료
;-----------------------------------------------------
; 함수 GetTextMidPoint
(defun GetTextMidPoint (dat10 dat11 dat72 dat73 nopi neobi / xp yp)
  (if (= dat72 dat73 0)
    (progn
      (setq xp (+ (car dat10) (/ neobi 2)))
      (setq yp (+ (cadr dat10) (/ nopi 2)))
    )
    (progn
      (if (= dat72 4)
        (progn
          (setq dat72 1)
          (setq dat73 2)
        )
      )
      (cond 
        ((= dat72 0) 
         (setq xp (+ (car dat11) (/ neobi 2))))
        ((= dat72 1) 
         (setq xp (car dat11)))
        ((or (= dat72 2) (= dat72 3) (= dat72 5)) 
         (setq xp (+ (car dat10) (/ (- (car dat11) (car dat10)) 2))))
      )
      (cond
        ((= dat73 0) 
         (setq yp (+ (cadr dat11) (/ nopi 2))))
        ((= dat73 1)
         (setq yp (+ (cadr dat10) (/ nopi 2))))
        ((= dat73 2)
         (setq yp (cadr dat11)))
        ((= dat73 3)
         (setq yp (- (cadr dat11) (/ nopi 2))))
      )
    )
  )
  (list xp yp)
); defun 종료
;-----------------------------------------------------
;   GetMtextBlabla
(defun GetMtextBlabla (blabla connect / stst sted bla ulaula sted)
  (setq stst (vl-string-search "{{" blabla))
  (setq sted (vl-string-search "}}" blabla))
  (while (and stst sted)
    (setq bla (substr blabla 1 stst))
    (setq ulaula (substr blabla (+ sted 3)))
    (setq blabla (strcat bla ulaula))
    (setq stst (vl-string-search "{{" blabla))
    (setq sted (vl-string-search "}}" blabla))
  )
  (setq ulaula "")
  (setq stst (vl-string-search "\\P" blabla))
  (while stst
    (setq bla (substr blabla 1 stst))
    (if (= ulaula "")
      (setq ulaula bla)
      (setq ulaula (strcat ulaula connect bla))
    )
    (setq blabla (substr blabla (+ stst 3)))
    (setq stst (vl-string-search "\\P" blabla))
  )
  (if (= ulaula "")
    (setq ulaula blabla)
    (setq ulaula (strcat ulaula connect blabla))
  )
  (setq stst nil)
  (setq stst (vl-string-search "\\" ulaula))
  (while stst
    (setq blabla (substr ulaula 1 (1- stst)))
    (setq sted (vl-string-search ";" ulaula))
    (setq ulaula (substr ulaula (+ sted 2)))
    (setq ulaula (strcat blabla ulaula))
    (setq ulaula (vl-string-subst "" "}" ulaula))
    (setq stst (vl-string-search "\\" ulaula))
  )
  ulaula
);함수08 defun 종료
;-----------------------------------------------------
; 함수 GetAreaCenter
(defun GetAreaCenter (pt hdObj / blabla i hdname
                      bndent entl mostL mostD mostR mostU 
                      bndss ptru ptld ptL ptD ptR ptU ptmc)
  (setvar 'CMDECHO 0)
  (setq i 0)
  (if hdObj
    (repeat (sslength hdObj)
      (setq hdname (ssname hdObj i))
      (setq i (1+ i))
      (vlax-put-property 
        (vlax-ename->vla-object hdname) 
        'Visible :vlax-false
      )
    )
  )
  (setq bndss (ssadd))
  (setq entl (entlast))
  (vl-catch-all-apply 
    '(lambda (x) (command "-BOUNDARY" "A" "O" "P" "I" "Y" "" x "")) 
    (list pt)
  )
  (setq mostL nil)
  (setq mostD nil)
  (setq mostR nil)
  (setq mostU nil)
  (setq bndent (entnext entl))
  (if bndent  
    (progn
      (ssadd bndent bndss)
      (vla-GetBoundingBox (vlax-ename->vla-object bndent) 'ptld 'ptru)
      (setq ptld (vlax-safearray->list ptld))
      (setq ptru (vlax-safearray->list ptru))
      (setq mostL (car ptld))
      (setq mostD (cadr ptld))
      (setq mostR (car ptru))
      (setq mostU (cadr ptru))
      (while (entnext bndent)
        (setq bndent (entnext bndent))
        (ssadd bndent bndss)
        (vla-GetBoundingBox (vlax-ename->vla-object bndent) 'ptld 'ptru)
        (setq ptld (vlax-safearray->list ptld))
        (setq ptru (vlax-safearray->list ptru))
        (setq mostL (min mostL (car ptld)))
        (setq mostD (min mostD (cadr ptld)))
        (setq mostR (max mostR (car ptru)))
        (setq mostU (max mostU (cadr ptru)))
      )
      (command "ERASE" bndss "")
      (setq ptmc (list (/ (+ mostL mostR) 2) (/ (+ mostD mostU) 2)))
      (setq blabla nil)
    )
    (progn
      (setq blabla T)
      (setq ptmc pt)
    )
  )
  (setq i 0)
  (if hdObj
    (repeat (sslength hdObj)
      (setq hdname (ssname hdObj i))
      (setq i (1+ i))
      (vlax-put-property (vlax-ename->vla-object hdname) 'Visible :vlax-true)
    )
  )
  (setq hdObj nil)
  (list ptmc blabla)
); defun 종료
;-----------------------------------------------------
; 함수 Mtext2Center
(defun Mtext2Center (ent kw cmd hdObj osm
                     / entdat mclist now01 now10 new10 
                     now71 new71 ptlu ptrd ptmc now01)
  (setvar 'CMDECHO 0)
  (command "UNDO" "BE")
  (setvar 'CMDECHO cmd)
  (setq entdat (entget ent))
  (setq now10 (assoc 10 entdat)); 삽입점의 좌표
  (setq now71 (assoc 71 entdat)); 부착점 ('5'가 중간중심)

  ; 옮길점 확인
  (cond
    ((= kw "B") 
     (progn
       (setq ptlu (getpoint "\n직사각형의 코너한곳을 선택해주시죠 :"))
       (setq ptrd (getcorner ptlu "\n나머지 한곳! :"))
       (setq ptmc (list (/ (+ (car ptlu) (car ptrd)) 2) (/ (+ (cadr ptlu) (cadr ptrd)) 2)))      
     ))
    ((= kw "A") 
     (progn
       (setq now01 (assoc 1 entdat)); 적힌 내용
       (setvar 'OSMODE 0)
       (setq mclist (GetAreaCenter (getpoint "\n영역내부 점을 선택해주세요 :") hdObj))
       (setvar 'OSMODE osm)
       (setq ptmc (car mclist))
       (if (cadr mclist) (princ (strcat "\"" (GetMtextBlabla (cdr now01) "/") "\"(은)는 영역확인이 안되네요? ㅎㅎ;")))
     ))
    ((= kw "V") (setq ptmc (getpoint "\n어느점에 맞춰드릴깝쇼? :")))
  )
  (setvar 'CMDECHO 0)
  ; 객체이동 및 특성수정
  (setq new10 (cons 10 ptmc))
  (setq entdat (subst new10 now10 entdat))

  (if (/= (cdr now71) 5)
    (progn
      (setq new71 (cons 71 5))
      (setq entdat (subst new71 now71 entdat))
    )
  )
  (entmod entdat)

  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)
); defun 종료
;-----------------------------------------------------
; 함수 Text2Center
(defun Text2Center (ent kw cmd hdObj osm
                     / entdat mclist now01 now11 new11 
                    now72 new72 now73 new73 ptlu ptrd ptmc now01)
  (setvar 'CMDECHO 0)
  (command "UNDO" "BE")
  (setvar 'CMDECHO cmd)
  (setq entdat (entget ent))
  (setq now11 (assoc 11 entdat));문자 정렬점좌표
  (setq now72 (assoc 72 entdat));문자 수평자리맞추기유형
  (setq now73 (assoc 73 entdat));문자 수직자리맞추기유형

  ; 옮길점 확인
  (cond
    ((= kw "B") 
     (progn
       (setq ptlu (getpoint "\n직사각형의 코너한곳을 선택해주시죠 :"))
       (setq ptrd (getcorner ptlu "\n나머지 한곳! :"))
       (setq ptmc (list (/ (+ (car ptlu) (car ptrd)) 2) (/ (+ (cadr ptlu) (cadr ptrd)) 2)))      
     ))
    ((= kw "A") 
     (progn
       (setq now01 (assoc 1 entdat)); 적힌 내용
       (setvar 'OSMODE 0)
       (setq mclist (GetAreaCenter (getpoint "\n영역내부 점을 선택해주세요 :") hdObj))
       (setvar 'OSMODE osm)
       (setq ptmc (car mclist))
       (if (cadr mclist) (princ (strcat "\"" (cdr now01) "\"(은)는 영역확인이 안되네요? ㅎㅎ;")))
     ))
    ((= kw "V") (setq ptmc (getpoint "\n어느점에 맞춰드릴깝쇼? :")))
  )
  (setvar 'CMDECHO 0)
  ; 객체이동 및 특성수정
  (if (/= (cdr now72) 1)
    (progn
      (setq new72 (cons 72 1))
      (setq entdat (subst new72 now72 entdat))              
    )
  )
  (if (/= (cdr now73) 2)
    (progn
      (setq new73 (cons 73 2))
      (setq entdat (subst new73 now73 entdat))              
    )
  )
  (setq new11 (cons 11 ptmc))
  (setq entdat (subst new11 now11 entdat))
  (entmod entdat)

  (command "UNDO" "E")
  (setvar 'CMDECHO cmd)
); defun 종료

;-----------------------------------------------------
; MTO 명령어설정
;-----------------------------------------------------
(defun C:MTO (/ *error* cmd osm flag kw ent
              hlm hld hbr hdObj hdname i option)
  (setq cmd (getvar 'CMDECHO))
  (setq osm (getvar 'OSMODE))
  (vl-load-com)
  (princ "\n여러줄문자 중앙정렬 명령접수!")

  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (redraw ent 4)
    (setvar 'CMDECHO 0)
    (setvar 'OSMODE osm)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (if hlm (setvar 'HPISLANDDETECTIONMODE hlm))
    (if hld (setvar 'HPISLANDDETECTION hld))
    (if hbr (setvar 'HPBOUNDRETAIN hbr))
    (if hdObj 
      (progn
        (setq i 0)
        (repeat (sslength hdObj)
          (setq hdname (ssname hdObj i))
          (setq i (1+ i))
          (vlax-put-property (vlax-ename->vla-object hdname) 'Visible :vlax-true)
        )
      )
    )
    (princ)
  )

  ; 사용자로부터 옵션확보
  (if (not oldMTO) (setq oldMTO "B"))
  (setq option (strcat "\n옵션을 골라주세요[박스중앙(B)/영역내부점(A)/점선택(V)] <" oldMTO ">:"))
  (setq kw (strcase (getstring option)))
  (if (and (/= kw "B") (/= kw "A") (/= kw "V"))
    (setq kw oldMTO); oldMTO는 전역변수
    (setq oldMTO kw)
  )
  (if (= kw "A")
    (progn
      (setq hlm (getvar 'HPISLANDDETECTIONMODE))
      (setq hld (getvar 'HPISLANDDETECTION))
      (setq hbr (getvar 'HPBOUNDRETAIN))
      (if hlm (setvar 'HPISLANDDETECTIONMODE 1))
      (setvar 'HPISLANDDETECTION 2)
      (setvar 'HPBOUNDRETAIN 1)
      (setq hdObj (ssget "A" (list (cons 0 "text,mtext"))))
    )
    (setq hdObj nil)
  )

  ; 사용자로부터 객체확보 루프
  (setq flag nil)
  (princ "\n")
  (while (not flag)
    (setq ent (car (entsel "객체를 선택해주시죠!(종료는 엔터)")))
    (if ent
      (progn
        (redraw ent 3)
        (if (= "MTEXT" (cdr (assoc 0 (entget ent))))
          (Mtext2Center ent kw cmd hdObj osm)
          (if (= "TEXT" (cdr (assoc 0 (entget ent))))
            (Text2Center ent kw cmd hdObj osm)
            (princ "\n해당객체는 여러줄문자 또는 문자가 아닙니다.")
          )
        )
        (redraw ent 4)
        (princ "\n계속하려면 ")
      )
      (setq flag T)
    )
  )
  (if hlm (setvar 'HPISLANDDETECTIONMODE hlm))
  (if hld (setvar 'HPISLANDDETECTION hld))
  (if hbr (setvar 'HPBOUNDRETAIN hbr))
  (setvar 'CMDECHO cmd)
  (princ "\n따라단! 여러줄문자 및 문자 중앙정렬 완료!")
  (princ)
); defun 종료

;-----------------------------------------------------
; MTOA 명령어설정
;-----------------------------------------------------
(defun C:MTOA (/ *error* cmd hlm hld hbr hdObj hdname press kind missMT
               entlen ents hdname i entlst ent entdat vlaentlst vlaent ptmc
               now01 now10 now71 now42 now43 mtxpt ss mclist new10 new71 
               now11 now72 now73 now40 neobi new11 new72 new73)
  (setq press (ssget "I"))
  (setq cmd (getvar 'CMDECHO))
  (setq hlm (getvar 'HPISLANDDETECTIONMODE))
  (setq hld (getvar 'HPISLANDDETECTION))
  (setq hbr (getvar 'HPBOUNDRETAIN))
  (princ "\n여러줄문자 일괄중앙정렬 명령접수!")
  (command "UNDO" "BE")
  (setvar 'CMDECHO 0)
  (if hlm (setvar 'HPISLANDDETECTIONMODE 1))
  (if hld (setvar 'HPISLANDDETECTION 2))
  (if hbr (setvar 'HPBOUNDRETAIN 1))
  (setq hdObj (ssget "A" (list (cons 0 "text,mtext"))))
  
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar 'CMDECHO 0)
    (command-s "UNDO" "E")
    (setvar 'CMDECHO cmd)
    (if hlm (setvar 'HPISLANDDETECTIONMODE hlm))
    (if hld (setvar 'HPISLANDDETECTION hld))
    (if hbr (setvar 'HPBOUNDRETAIN hbr))
    (if vlaentlst 
      (progn
        (setq i 0)
        (repeat entlen
          (vlax-put-property 
            (nth i vlaentlst) 
            'Visible :vlax-true
          )
          (setq i (1+ i))
        )
      )
    )
    (if hdObj 
      (progn
        (setq i 0)
        (repeat (sslength hdObj)
          (setq hdname (ssname hdObj i))
          (setq i (1+ i))
          (vlax-put-property (vlax-ename->vla-object hdname) 'Visible :vlax-true)
        )
      )
    )
    (princ)
  )
  
  (vl-load-com)
  (if press
    (progn
      (setq ents (ssadd))
      (setq i 0)
      (repeat (sslength press)
        (setq ent (ssname press i))
        (setq kind (cdr (assoc 0 (entget ent))))
        (if (or (= kind "TEXT") (= kind "MTEXT"))
          (ssadd ent ents)
        )
        (setq i (1+ i))
      )
      (if (zerop (sslength ents))
        (setq ents nil)
      )
    )
    (setq ents nil)
  )
  (if (not ents)
    (setq ents (ssget (list (cons 0 "TEXT,MTEXT"))))
  )
  ; 객체확보 및 명령수행루프진입
  (setq entlen (sslength ents))
  (setq entlst nil)
  (setq missMT "")
  (setq i 0)
  (repeat entlen
    (setq ent (ssname ents i))
    (setq entlst (cons ent entlst))
    (setq vlaent (vlax-ename->vla-object ent))
    (setq vlaentlst (cons vlaent vlaentlst))
    (ssdel ent hdObj)
    (setq i (1+ i))
  )
  (setq entlst (reverse entlst))
  (setq vlaentlst (reverse vlaentlst))
  (setq i 0)
  (if hdObj
    (repeat (sslength hdObj)
      (setq hdname (ssname hdObj i))
      (setq i (1+ i))
      (vlax-put-property 
        (vlax-ename->vla-object hdname) 
        'Visible :vlax-false
      )
    )
  )
  (setq i 0)
  (repeat entlen
    (vlax-put-property 
      (nth i vlaentlst) 
      'Visible :vlax-false
    )
    (setq i (1+ i))
  )
  (setq i 0)
  (repeat entlen
    (setq ent (nth i entlst))
    (setq vlaent (nth i vlaentlst))
    (vlax-put-property vlaent 'Visible :vlax-true)
    (setq entdat (entget ent))
    (setq ptmc nil)
    (if (= "MTEXT" (cdr (assoc 0 entdat)))
      (progn
        (setq now01 (assoc 1 entdat));여러줄문자 내용
        (setq now10 (assoc 10 entdat));여러줄문자 삽입점좌표
        (setq now71 (assoc 71 entdat));여러줄문자 부착점위치
        (setq now42 (assoc 42 entdat));여러줄문자 너비
        (setq now43 (assoc 43 entdat));여러줄문자 높이
        (setq mtxpt (GetMtextMidPoint (cdr now10) (cdr now71) (cdr now42) (cdr now43)))
        (setq mclist (GetAreaCenter mtxpt nil))
        (setq ptmc (car mclist))
        (if (cadr mclist) 
          (if (= (strlen missMT) 0)
            (setq missMT (strcat "\n\"" (GetMtextBlabla (cdr now01) "/") "\""))
            (setq missMT (strcat missMT "하고, \"" (GetMtextBlabla (cdr now01) "/") "\""))
          )
        )
        (setq new10 (cons 10 ptmc))
        (setq entdat (subst new10 now10 entdat))
        (if (/= (cdr now71) 5)
          (progn
            (setq new71 (cons 71 5))
            (setq entdat (subst new71 now71 entdat))
          )
        )
        (entmod entdat)
      )
      (if (= "TEXT" (cdr (assoc 0 entdat)))
        (progn
          (setq now01 (assoc 1 entdat));문자 내용
          (setq now10 (assoc 10 entdat));문자 기본좌표
          (setq now11 (assoc 11 entdat));문자 정렬점좌표
          (setq now72 (assoc 72 entdat));문자 수평자리맞추기유형
          (setq now73 (assoc 73 entdat));문자 수직자리맞추기유형
          (setq now40 (assoc 40 entdat));문자 높이
          (setq neobi nil)
          (if (= (cdr now72) 0)
            (progn
              (setq entdat (subst (cons 72 2) now72 entdat))
              (if (= (cdr now73) 0)
                (setq entdat (subst (cons 11 (cdr now10)) now11 entdat))
              )
              (entmod entdat)
              (setq neobi (abs (- (car (cdr now10)) (car (cdr (assoc 11 entdat))))))
              (setq entdat (subst (cons 72 0) (cons 72 2) entdat))
            )
          )
          (setq mtxpt (GetTextMidPoint (cdr now10) (cdr now11) (cdr now72) (cdr now73) (cdr now40) neobi))
          (setq mclist (GetAreaCenter mtxpt nil))
          (setq ptmc (car mclist))
          (if (cadr mclist)
            (if (= (strlen missMT) 0)
              (setq missMT (strcat "\n\"" (cdr now01) "\""))
              (setq missMT (strcat missMT "하고, \"" (cdr now01) "\""))
            )
          )
          (if (/= (cdr now72) 1)
            (progn
              (setq new72 (cons 72 1))
              (setq entdat (subst new72 now72 entdat))              
            )
          )
          (if (/= (cdr now73) 2)
            (progn
              (setq new73 (cons 73 2))
              (setq entdat (subst new73 now73 entdat))              
            )
          )
          (setq new11 (cons 11 ptmc))
          (setq entdat (subst new11 now11 entdat))
          (entmod entdat)
        )
      )
    )
    (vlax-put-property vlaent 'Visible :vlax-false)
    (setq i (1+ i))
  ); repeat 종료
  (setq i 0)
  (repeat entlen
    (vlax-put-property 
      (nth i vlaentlst) 
      'Visible :vlax-true
    )
    (setq i (1+ i))
  )
  (setq vlaentlst nil)
  (setq i 0)
  (if hdObj
    (repeat (sslength hdObj)
      (setq hdname (ssname hdObj i))
      (setq i (1+ i))
      (vlax-put-property 
        (vlax-ename->vla-object hdname) 
        'Visible :vlax-true
      )
    )
  )
  (command "UNDO" "E")
  (if hlm (setvar 'HPISLANDDETECTIONMODE hlm))
  (if hld (setvar 'HPISLANDDETECTION hld))
  (if hbr (setvar 'HPBOUNDRETAIN hbr))
  (setq hdObj nil)
  (setvar 'CMDECHO cmd)
  (princ "\n따라단! 여러줄문자 및 문자 일괄중앙정렬 완료!")
  (if (> (strlen missMT) 0)
    (princ (strcat missMT "(은)는 영역확인이 안되네요? ㅎㅎ;"))
  )
  (princ)
); defun 종료