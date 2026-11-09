;=====================================================
;  CNC 색상번호교체
;  만든이 김호영 (@hogiyo95)

;  Color Number Change
;  선택한 색상번호에 해당하는 레이어와 객체의
;  색상을 지정한 번호로 변경합니다.
;  블록내부탐색여부를 입력받습니다.
;  모든 블록의 내부를 탐색하므로, 
;  경우에 따라서 비효율적일 수도 있기 때문입니다.

;  제작: 2024.05.29
;=====================================================
;-----------------------------------------------------
; 보조함수설정
;-----------------------------------------------------
; 함수 IntegerCheck
(defun IntegerCheck (real)
  (if (= real (fix real)) T)
);defun 종료
;-----------------------------------------------------
; 함수 GetNameofClr
(defun GetNameofClr (clrcd / cname ccdstr patt0 patt1 patt2 patt3 patt4 patt5 patt6 patt8)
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
    ((= clrcd 256) (setq cname "바이레이어"))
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
  (strcat ccdstr "(" cname ")")
);defun 종료
;-----------------------------------------------------
; 함수 BlkCheck
(defun BlkCheck (str / len flag i cha)
  (setq len (strlen str))
  (setq flag T)
  (setq i 0)
  (while (and flag (< i len))
    (setq cha (substr str (- len i) 1))
    (if (or (eq cha "*") (eq cha "|") (eq cha "\\") (eq cha ":") 
            (eq cha ";") (eq cha "?") (eq cha "\"") (eq cha "\"")
            (eq cha "<") (eq cha ">") (eq cha ",") (eq cha "=") (eq cha "`")
        )
      (setq flag nil)
    )
    (setq i (1+ i))
  )
  flag
);defun 종료

;-----------------------------------------------------
; CNC 메인명령어설정
;-----------------------------------------------------
(defun c:CNC (/ *error* cmd fdia ent entlen i option kw nowclr newclr vlaLAY chkLAY LAYnm 
              yoso yosdat yos62 pattR txteul txtro blks blk balert blkname)
  (setq cmd (getvar "cmdecho"))
  (setq fdia (getvar "FILEDIA"))

  (setvar "cmdecho" 0)
  (command "undo" "be")

  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar "cmdecho" 0)
    (if ent
      (repeat (setq i entlen)
        (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-false)
      )
    )
    (setvar "FILEDIA" fdia)
    (command-s "undo" "e")
    (setvar "cmdecho" cmd)
    (princ)
  )
  
  (setq option "\n색상번호 몇 번을 <>:")
  (setq nowclr (getint option))
  (if (not (and (IntegerCheck nowclr) (< 0 nowclr) (> 256 nowclr)))
    (setq nowclr nil)
  )
  (while (not nowclr)
    (setq option "\n색상번호 몇 번을(1~255 사이의 정수 입력) <>:")
    (setq nowclr (getint option))
    (if (not (and (IntegerCheck nowclr) (< 0 nowclr) (> 256 nowclr)))
      (setq nowclr nil)
    )
  )
  (setq option "\n색상번호 몇 번으로 대치해드릴까요? <>:")
  (setq newclr (getint option))
  (if (not (and (IntegerCheck newclr) (<= 0 newclr) (>= 256 newclr)))
    (setq newclr nil)
  )
  (while (not newclr)
    (setq option "\n색상번호 몇 번으로 대치해드릴까요?(1~255 사이의 정수 입력) <>:")
    (setq newclr (getint option))
    (if (not (and (IntegerCheck newclr) (<= 0 newclr) (>= 256 newclr)))
      (setq newclr nil)
    )
  )
  
  (if (and (< 0 newclr) (> 256 newclr))
    (progn
      (setq vlaLAY (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))))
      (setq chkLAY (tblnext "LAYER" T))
      (while chkLAY
        (setq LAYnm (cdr (assoc 2 chkLAY)))
        (if (= nowclr (cdr (assoc 62 chkLAY)))
          (vla-put-Color (vla-item vlaLAY LAYnm) newclr)
        )
        (setq chkLAY (tblnext "LAYER"))
      )
    )
  )

  (setq ent (ssget "X" (list (cons 62 nowclr))))
  (if ent 
    (progn
      (setq entlen (sslength ent))
      (repeat (setq i entlen)
        (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-true)
      )
      (setq i 0)
      (repeat entlen
        (setq yoso (ssname ent i))
        (setq yosdat (entget yoso))
        (setq yos62 (assoc 62 yosdat))
        (if (= nowclr (cdr yos62))
          (progn
            (setq yosdat (subst (cons 62 newclr) yos62 yosdat))
            (entmod yosdat)
          )
        )
        (setq i (1+ i))
      )
      (repeat (setq i entlen)
        (vla-highlight (vlax-ename->vla-object (ssname ent (setq i (1- i)))) :vlax-false)
      )
    )
  )
  (if (not oldCNC) (setq oldCNC "Y"))
  (setq option (strcat "\n모든 블록의 내부를 탐색하여 " (itoa nowclr) "색상을 교체하시겠습니까? [예(Y)/아니오(N)] <" oldCNC ">:"))
  (setq kw (strcase (getstring option)))
  (if (or (= kw "Y") (= kw "N")) 
    (setq oldCNC kw) 
    (setq kw oldCNC)
  )
  (if (= kw "Y")
    (progn
      (setvar "FILEDIA" 0)
      (setq blks (vla-get-Blocks (vla-get-ActiveDocument (vlax-get-acad-object))))
      (vlax-for blk blks
        (setq blkname (vla-get-Name blk))
        ;(princ (strcat "\n" blkname))
        (if (BlkCheck blkname)
          (progn
            (setq balert (vl-catch-all-apply '(lambda (x) (command "-BEDIT" x)) (list blkname)))
            (if (not (vl-catch-all-error-p balert))
              (progn
                ;(command "-BEDIT" blkname)
                (setq ent (ssget "X" (list (cons 62 nowclr))))
                (if ent
                  (progn
                    (setq entlen (sslength ent))
                    (setq yoslst nil)
                    (setq i 0)
                    (repeat entlen
                      (setq yoso (ssname ent i))
                      (setq yosdat (entget yoso))
                      (setq yos62 (assoc 62 yosdat))
                      (if (= nowclr (cdr yos62))
                        (progn
                          (setq yosdat (subst (cons 62 newclr) yos62 yosdat))
                          (entmod yosdat)
                        )
                      )
                      (setq i (1+ i))
                    )
                    (initcommandversion 1)
                    (command "_.BCLOSE" "_sav")
                    ;(vl-catch-all-apply '(lambda (x) (command "_.BCLOSE" pause)) (list T))
                  )
                  (command "_.BCLOSE")
                )
              )
            )
          )
        )
      )
      (setvar "FILEDIA" fdia)
    )
  )
  
  (setq pattR "4,[678]#,1[345689]#,20#,256")
  (setq txteul "을")
  (if (wcmatch (itoa nowclr) pattR) (setq txtro "를"))
  (setq txtro "으로")
  (if (wcmatch (itoa newclr) pattR) (setq txtro "로"))

  (princ (strcat "\n" (GetNameofClr nowclr) txteul " " (GetNameofClr newclr) txtro " 교체완료!"))
  (command "REGEN")
  (command "undo" "e")
  (setvar "cmdecho" cmd)
  (princ)
);defun 종료