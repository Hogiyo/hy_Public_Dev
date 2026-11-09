;=====================================================
;  CBAL 색상기준레이어정리
;  만든이 김호영 (@hogiyo95)

;  Color Base Arrange Layers
;  선택객체에 대하여 색상기준으로 레이어를 재정리합니다.
;  선종류도 반영하여 별도 레이어로 분리해둡니다.
;  레이어명은 "cbl(색상색인)(색상명)(선종류)"입니다.
;  객체 선택후 'CBAL'입력하시면 됩니다.

;  제작: 2024.01.15
;=====================================================
;-----------------------------------------------------
; 보조함수설정
;-----------------------------------------------------
; 함수 GetNameofClrLay
(defun GetNameofClrLay (clrcd / cname ccdstr patt0 patt1 patt2 patt3 patt4 patt5 patt6 patt8)
  (setq cname "미상")
  (cond
    ((= clrcd 0) (setq cname "바이블록"))
    ((= clrcd 1) (setq cname "빨강"))
    ((= clrcd 2) (setq cname "노랑"))
    ((= clrcd 3) (setq cname "초록"))
    ((= clrcd 4) (setq cname "하늘"))
    ((= clrcd 5) (setq cname "파랑"))
    ((= clrcd 6) (setq cname "선홍"))
    ((= clrcd 7) (setq cname "하양"))
    ((= clrcd 8) (setq cname "(50)회색"))
    ((= clrcd 9) (setq cname "(25)회색"))
    ((= clrcd 250) (setq cname "검정"))
    ((= clrcd 251) (setq cname "(61)회색"))
    ((= clrcd 252) (setq cname "(60)회색"))
    ((= clrcd 253) (setq cname "(40)회색"))
    ((= clrcd 254) (setq cname "(20)회색"))
    ((= clrcd 255) (setq cname "참된하양"))
    ((and (>= clrcd 10) (< clrcd 20)) (setq cname "빨강"))
    ((and (>= clrcd 20) (< clrcd 30)) (setq cname "빨간주황"))
    ((and (>= clrcd 30) (< clrcd 40)) (setq cname "주황"))
    ((and (>= clrcd 40) (< clrcd 50)) (setq cname "노란주황"))
    ((and (>= clrcd 50) (< clrcd 60)) (setq cname "노랑"))
    ((and (>= clrcd 60) (< clrcd 70)) (setq cname "노란연두"))
    ((and (>= clrcd 70) (< clrcd 80)) (setq cname "연두"))
    ((and (>= clrcd 80) (< clrcd 90)) (setq cname "초록빛연두"))
    ((and (>= clrcd 90) (< clrcd 100)) (setq cname "초록"))
    ((and (>= clrcd 100) (< clrcd 110)) (setq cname "초록빛옥색"))
    ((and (>= clrcd 110) (< clrcd 120)) (setq cname "옥색"))
    ((and (>= clrcd 120) (< clrcd 130)) (setq cname "하늘빛옥색"))
    ((and (>= clrcd 130) (< clrcd 140)) (setq cname "하늘"))
    ((and (>= clrcd 140) (< clrcd 150)) (setq cname "하늘빛용달"))
    ((and (>= clrcd 150) (< clrcd 160)) (setq cname "용달"))
    ((and (>= clrcd 160) (< clrcd 170)) (setq cname "파란용달"))
    ((and (>= clrcd 170) (< clrcd 180)) (setq cname "파랑"))
    ((and (>= clrcd 180) (< clrcd 190)) (setq cname "파란보라"))
    ((and (>= clrcd 190) (< clrcd 200)) (setq cname "보라"))
    ((and (>= clrcd 200) (< clrcd 210)) (setq cname "선홍빛보라"))
    ((and (>= clrcd 210) (< clrcd 220)) (setq cname "선홍"))
    ((and (>= clrcd 220) (< clrcd 230)) (setq cname "선홍빛분홍"))
    ((and (>= clrcd 230) (< clrcd 240)) (setq cname "분홍"))
    ((and (>= clrcd 240) (< clrcd 250)) (setq cname "빨간분홍"))
    (princ "\n범위 내의 정수가 아닙니다")
  );색상명cond 종료

  (setq ccdstr (itoa clrcd))
  (setq patt0 "[159]0,1[37]0,210")
  (setq patt1 "#1,1#1,2[01234]1")
  (setq patt2 "#2,1#2,2[01234]2")
  (setq patt3 "#3,1#3,2[01234]3")
  (setq patt4 "#[456789],1#[456789],2[01234][456789]")
  (setq patt5 "#[579],1#[579],2[01234][579]")
  (setq patt6 "#[6789],1#[6789],2[01234][6789]")
  (setq patt8 "#[89],1#[89],2[01234][89]")
  (cond 
    ((wcmatch ccdstr patt0) (setq cname (strcat "참된" cname)))
    ((wcmatch ccdstr patt1) (setq cname (strcat "연한" cname)))
    ((wcmatch ccdstr patt2) (setq cname (strcat "진한" cname)))
    ((wcmatch ccdstr patt3) (setq cname (strcat "탁한" cname)))
    ((wcmatch ccdstr patt5) (setq cname (strcat "데탁한" cname)))
    (T (princ))
  );접두사cond 종료
  (if (wcmatch ccdstr patt4) (setq cname (strcat "어두운" cname)))
  (if (wcmatch ccdstr patt6) (setq cname (strcat "어둡디" cname)))
  (if (wcmatch ccdstr patt8) (setq cname (strcat "어둡디" cname)))
  (while (< (strlen ccdstr) 3)
    (setq ccdstr (strcat "0" ccdstr))
  )
  (strcat "cbl" ccdstr cname)
);defun 종료
;-----------------------------------------------------
; CBAL 메인명령어설정
;-----------------------------------------------------
(defun c:CBAL (/ *error* ent entlen i yoso yosdat olayNm nlayNm yosClr yos62 yosLT yos6 vlaYL cmd)
  (setq cmd (getvar "cmdecho"))
  (princ "\n색상기준으로 레이어정리할 객체를 선택해주세요")
  (setq ent (ssget))
  (while (not ent)
    (princ "\n색상기준으로 레이어정리할 객체를 선택을 해주세요")
    (setq ent (ssget))
  )
  (setvar "cmdecho" 0)
  (command "undo" "be")
  (setq entlen (sslength ent))
  (repeat (setq i entlen)
    (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-true)
  )
  
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar "cmdecho" 0)
    (repeat (setq i entlen)
      (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-false)
    )
    (command-s "undo" "e")
    (setvar "cmdecho" cmd)
    (princ)
  )
  
  (setq i 0)
  (repeat entlen
    (setq yoso (ssname ent i))
    (setq yosdat (entget yoso))
    (setq olayNm (cdr (assoc 8 yosdat)))
    (if (assoc 62 yosdat)
      (progn
        (setq yosclr (cdr (assoc 62 yosdat)))
        (setq nlayNm (GetNameofClrLay yosclr))
        (setq yos62 (cons 62 yosclr))
        (setq yosdat (subst (cons 62 256) yos62 yosdat))
      )
      (progn
        (setq yosclr (cdr (assoc 62 (tblsearch "layer" olayNm))))
        (setq nlayNm (GetNameofClrLay yosclr))
      )
    )
    (if (assoc 6 yosdat)
      (progn
        (setq yosLT (cdr (assoc 6 yosdat)))
        (setq nlayNm (strcat nlayNm yosLT))
        (setq yos6 (cons 6 yosLT))
        (setq yosdat (subst (cons 6 "ByLayer") yos6 yosdat))
      )
      (progn
        (setq yosLT (cdr (assoc 6 (tblsearch "layer" olayNm))))
        (setq nlayNm (strcat nlayNm yosLT))
      )
    )
    (if (not (tblsearch "layer" nlayNm))
      (progn
        (setq vlaYL (vla-add (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))) nlayNm))
        (if (= yosclr 0) (vla-put-Color vlaYL 7) (vla-put-Color vlaYL yosclr))
        (vla-put-Linetype vlaYL yosLT)
      )
    );if 종료
    (setq nlayNm (cons 8 nlayNm))
    (setq olayNm (cons 8 olayNm))
    (setq yosdat (subst nlayNm olayNm yosdat)) 
    (entmod yosdat)
    (setq i (1+ i))
  )
  (repeat (setq i entlen)
    (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-false)
  )
  (command "REGEN")
  (command "undo" "e")
  (setvar "cmdecho" cmd)
  (princ)
);defun 종료