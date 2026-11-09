;=====================================================
;  CECL 색상바꾸기
;  만든이 김호영 (@hogiyo95)

;  객체 선택 후 다음명령어 입력하시면 됩니다.

;  CE 객체의 색상변경 (change Color of Entity)
;    (L) BYLAYER
;    (B) BYBLOCK
;    (S) 스포이드 <참조객체>
;    (C) 색상입력 <1~255/G/T>
;         (G) 회색계열 <0~100>       
;         (T) 트루컬러 <R,G,B>

;  CL 객체가 속한 레이어의 색상변경 (change Color of Layer)
;    (S) 스포이드 <참조객체>
;    (C) 색상입력 <1~255/G/T>
;         (G) 회색계열 <0~100>
;         (T) 트루컬러 <R,G,B>

;  CCL 현재레이어의 색상변경 (change Color of CLayer)
;    (S) 스포이드 <참조객체>
;    (C) 색상입력 <1~255/G/T>
;         (G) 회색계열 <0~100>
;         (T) 트루컬러 <R,G,B>

;  제작: 2023.12.04
;=====================================================
;-----------------------------------------------------
; 보조함수설정
;-----------------------------------------------------
; 함수 IntegerCheck
(defun IntegerCheck (real)
  (if (= real (fix real)) T)
);defun 종료
;-----------------------------------------------------
; 함수 BanOlym
(defun BanOlym (real)
  (if (> (- real (fix real)) 0.5) (1+ (fix real)) (fix real))
);defun 종료
;-----------------------------------------------------
; 함수 CodeClrCheck
(defun CodeClrCheck (refent)
  (not (assoc 420 (entget refent))) 
);defun 종료
;-----------------------------------------------------
; 함수 OwnClrCheck
(defun OwnClrCheck (refent)
  (if (assoc 62 (entget refent)) T)
);defun 종료
;-----------------------------------------------------
; 함수 LAYCodeClrCheck
(defun LAYCodeClrCheck (LayNm / Lay62 vla-e4chk e4chkRGB e4chkR e4chkG e4chkB 
                        doc doclayers vla-layer RealRGB RealR RealG RealB RealRGBstr e4chkRGBstr)
  (setvar "cmdecho" 0)
  (setq Lay62 (cdr (assoc 62 (tblsearch "layer" LayNm))))
  (entmake (list (cons 0 "LINE") (cons 62 Lay62) (cons 10 '(0 0)) (cons 11 '(10 10))))
  (setq e4chk (entlast))
  (setq vla-e4chk (vlax-ename->vla-object e4chk))
  (setq e4chkRGB (vlax-get-property vla-e4chk 'TrueColor))
  (setq e4chkR (vlax-get-property e4chkRGB 'Red))
  (setq e4chkG (vlax-get-property e4chkRGB 'Green))
  (setq e4chkB (vlax-get-property e4chkRGB 'Blue))
  (setq e4chkRGBstr (strcat (itoa e4chkR) "," (itoa e4chkG) "," (itoa e4chkB)))
  (command "erase" e4chk "")
  (setvar "cmdecho" 1)

  (setq doc (vla-get-ActiveDocument (vlax-get-Acad-Object)))
  (setq doclayers (vla-get-Layers doc))
  (setq vla-layer (vla-Item doclayers LayNm))
  (setq RealRGB (vla-get-truecolor vla-layer))
  (setq RealR (vlax-get-property RealRGB 'Red))
  (setq RealG (vlax-get-property RealRGB 'Green))
  (setq RealB (vlax-get-property RealRGB 'Blue))
  (setq RealRGBstr (strcat (itoa RealR) "," (itoa RealG) "," (itoa RealB)))

  (princ (strcat "\n실제 레이어색상은 (" RealRGBstr "), 유사색상은 (" e4chkRGBstr ")\n"))
  (if (= RealRGBstr e4chkRGBstr) "CODE" RealRGBstr)
);defun 종료
;-----------------------------------------------------
; 함수 GetElayData
(defun GetElayData (ent1 / elayNm txteul pattE lcrslt elyClr elyRGBstr elycdp)
  (setq elayNm (cdr (assoc 8 (entget ent1))))
  (setq txteul "을")
  (setq elyClr 0)
  (setq elyRGBstr "")
  (setq pattE "*[2459]")
  (if elayNm
    (progn
      (setq lcrslt (LAYCodeClrCheck elayNm))
      (if (= lcrslt "CODE")
        (progn
          (setq elyClr (cdr (assoc 62 (tblsearch "layer" elayNm))))
          (if (wcmatch (itoa elyClr) pattE) (setq txteul "를"))
          (princ (strcat "\n객체색상이 Bylayer인 관계로, 레이어색상인 '" (itoa elyClr) "'" txteul " 가져왔어요"))
          (setq elycdp "CODE")
        );코드칼라일 경우 progn 종료
        (progn
          (setq elyClr (cdr (assoc 62 (tblsearch "layer" elayNm))))
          (setq elyRGBstr lcrslt)
          (if (wcmatch elyRGBstr pattE) (setq txteul "를"))
          (princ (strcat "\n객체색상이 Bylayer인 관계로, 레이어색상인 트루컬러 '" elyRGBstr "'" txteul " 가져왔어요"))
          (setq elycdp "TRUE")
        );트루칼라일 경우 progn 종료
    );if 종료
    );progn 종료
    (progn
      (princ "\nGetElayData에서 객체가 속한 레이어를 찾지 못했어요")
    );오류 progn 종료
  );if 종료
 (list elyClr elyRGBstr elycdp)
);defun 종료
;-----------------------------------------------------
; 함수 GetRGBstr
(defun GetRGBstr (dat420 / datR datG datB)
  (setq datR (itoa (logand (lsh dat420 -16) 255)))
  (setq datG (itoa (logand (lsh dat420 -8) 255)))
  (setq datB (itoa (logand dat420 255)))
  (strcat datR "," datG "," datB)
);defun 종료
;-----------------------------------------------------
; 함수 GetalmostCODE
(defun GetalmostCODE (ent funcd / ent1 almost newRGB newRGBstr)
  (setq ent1 (ssname ent 0))
  (setq newRGBstr "0,0,0")
  (setq almost (cdr (assoc 62 (entget ent1))))
  (if (/= funcd 0)
    (progn
      (setq newRGB (cdr (assoc 420 (entget ent1))))
      (setq newRGBstr (GetRGBstr newRGB))
    )
  )
  (list almost newRGBstr)
);defun 종료
;-----------------------------------------------------
; 함수 DeclareNameofCLR
(defun DeclareNameofCLR (clrcd RGBstr funcd / cname ccdstr patt0 patt1 patt2 patt3 patt4 patt5 patt6 patt8 txtro pattR)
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
    ((= clrcd 8) (setq cname "50회색"))
    ((= clrcd 9) (setq cname "25회색"))
    ((= clrcd 250) (setq cname "검정"))
    ((= clrcd 251) (setq cname "61회색"))
    ((= clrcd 252) (setq cname "60회색"))
    ((= clrcd 253) (setq cname "40회색"))
    ((= clrcd 254) (setq cname "20회색"))
    ((= clrcd 255) (setq cname "하양"))
    ((= clrcd 300) (setq cname "참된하양"))
    ((= clrcd 505) (setq cname "에러"))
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

  (setq txtro "으로")
  (setq pattR "4,[678]#,1[345689]#,20#")
  (if (wcmatch ccdstr pattR) (setq txtro "로"))

  (if (/= clrcd 505)
    (cond
      ((= funcd 0) (princ (strcat "\n 색상을 어떻게 바꿀지는 " cname "...")))
      ((= funcd 1) (princ (strcat "\n선택한 객체의 색상을 " cname "(" ccdstr ")" txtro " 바꿨어요")))
      ((= funcd 2) (princ (strcat "\n선택한 객체의 레이어색상을 " cname "(" ccdstr ")" txtro " 바꿨어요")))
      ((= funcd 3) (princ (strcat "\n현재레이어의 색상을 " cname "(" ccdstr ")" txtro " 바꿨어요")))
      ((= funcd 4) (princ (strcat "\n선택한 객체의 색상을 트루컬러 " cname "(" RGBstr ")" txtro " 바꿨어요")))
      ((= funcd 5) (princ (strcat "\n선택한 객체의 레이어색상을 트루컬러 " cname "(" RGBstr ")" txtro " 바꿨어요")))
      ((= funcd 6) (princ (strcat "\n현재레이어의 색상을 트루컬러 " cname "(" RGBstr ")" txtro " 바꿨어요")))
      (T (princ "\nDeclareNameofCLR에서 콘드오류 펑션코드확인요망"))
    );출력물cond 종료
    (princ (strcat "(" RGBstr ")"))
  )
);defun 종료
;-----------------------------------------------------
; 함수 ChangeClr-fromCODE
(defun ChangeClr-fromCODE (ent clrcd funcd / i yosdat yoslay yoslyL)
  (cond
    ((= funcd "CE")
      (progn
        (setvar "cmdecho" 0)
        (command "change" ent "" "p" "c" clrcd "")
        (DeclareNameofCLR clrcd "" 1)
        (setvar "cmdecho" 1)
      );progn 종료
    )
    ((= funcd "CL")
      (progn
        (setq i 0)
        (setq yoslyL nil)
        (setvar "cmdecho" 0)
        (repeat (sslength ent)
          (setq yosdat (entget (ssname ent i)))
          (setq yoslay (cdr (assoc 8 yosdat)))
          (if (not (member yoslay yoslyL))
            (setq yoslyL (cons yoslay yoslyL))
          )
          (setq i (1+ i))
        )
        (foreach sellay yoslyL
          (command "-layer" "c" clrcd sellay "")
        );foreach 종료
        (setvar "cmdecho" 1)
        (DeclareNameofCLR clrcd "" 2)
      );progn 종료
    )
    ((= funcd "CCL")
      (progn
        (setvar "cmdecho" 0)
        (command "-layer" "c" clrcd "" "")
        (setvar "cmdecho" 1)
        (DeclareNameofCLR clrcd "" 3)
      );progn 종료
    )
    (T (princ "\nChangeClr-fromCODE에서 콘드오류 펑션코드확인요망"))
  );cond 종료
);defun 종료
;-----------------------------------------------------
; 함수 ChangeClr-fromRGB
(defun ChangeClr-fromRGB (ent almost RGBstr funcd GRAYp / i yosdat yoslay yoslyL almost)
  (cond
    ((= funcd "CE")
      (progn
        (setvar "cmdecho" 0)
        (command "change" ent "" "p" "c" "t" RGBstr "")
        (setvar "cmdecho" 1)
        (setq almost (car (GetalmostCODE ent 0)))
        (if GRAYp (setq almost 505))
        (DeclareNameofCLR almost RGBstr 4)
      );progn 종료
    )
    ((= funcd "CL")
      (progn
        (setq i 0)
        (setq yoslyL nil)
        (setvar "cmdecho" 0)
        (repeat (sslength ent)
          (setq yosdat (entget (ssname ent i)))
          (setq yoslay (cdr (assoc 8 yosdat)))
          (if (not (member yoslay yoslyL))
            (setq yoslyL (cons yoslay yoslyL))
          )
          (setq i (1+ i))
        )
        (foreach sellay yoslyL
            (command "-layer" "c" "t" RGBstr sellay "")
        )
        (setvar "cmdecho" 1)
        (setq almost (car (GetElaydata (ssname ent 0))))
        (if GRAYp (setq almost 505))
        (DeclareNameofCLR almost RGBstr 5)        
      );progn 종료
    )
    ((= funcd "CCL")
      (progn
        (setvar "cmdecho" 0)
        (command "-layer" "c" "t" RGBstr "" "")
        (setvar "cmdecho" 1)
        (setq almost (cdr (assoc 62 (tblsearch "layer" (getvar "CLAYER")))))
        (if GRAYp (setq almost 505))
        (DeclareNameofCLR almost RGBstr 6)
      );progn 종료
    )
    (T (princ "\nChangeClr-fromRGB에서 콘드오류 펑션코드확인요망"))
  );cond 종료
);defun 종료
;-----------------------------------------------------
; 함수 ChangeClr-GRAY
(defun ChangeClr-GRAY (ent opG funcd / Ccase rgbrate gkw trueG)
  (setq Ccase "TRUE")
  (cond
    ((= opG 100.00) (progn (setq gkw 250) (setq Ccase "CODE")))
    ((= opG 61.00) (progn (setq gkw 251) (setq Ccase "CODE")))
    ((= opG 60.00) (progn (setq gkw 252) (setq Ccase "CODE")))
    ((= opG 50.00) (progn (setq gkw 8) (setq Ccase "CODE")))
    ((= opG 40.00) (progn (setq gkw 253) (setq Ccase "CODE")))
    ((= opG 25.00) (progn (setq gkw 9) (setq Ccase "CODE")))
    ((= opG 20.00) (progn (setq gkw 254) (setq Ccase "CODE")))
    ((= opG 0.01) (progn (setq gkw 255) (setq Ccase "CODE")))
    ((= opG 0.00) (progn (setq gkw 7) (setq Ccase "CODE")))
  )
    (if (= Ccase "TRUE")
      (progn
        (setq rgbrate (BanOlym (* 2.55 (- 100 opG))))
        (setq trueG (strcat (itoa rgbrate) "," (itoa rgbrate) "," (itoa rgbrate)))
      )
      (princ "\n0~100 범위 내에서 입력해주세요")
    )

  (cond
    ((= funcd "CE") 
     (if (= Ccase "CODE")
       (ChangeClr-fromCODE ent gkw "CE")
       (progn
          (ChangeClr-fromRGB ent 0 trueG "CE" T)
          (if (IntegerCheck opG)  
            (princ (strcat "\n선택한 객체의 색상을 " (itoa (fix opG)) "회색으로 바꿨어요"))
            (princ (strcat "\n선택한 객체의 색상을 " (rtos opG 2 2) "회색으로 바꿨어요"))
          );if 종료
       )
      );if 종료
    )
    ((= funcd "CL") 
     (if (= Ccase "CODE")
       (ChangeClr-fromCODE ent gkw "CL")
       (progn
          (ChangeClr-fromRGB ent 0 trueG "CL" T)
          (if (IntegerCheck opG)  
            (princ (strcat "\n선택한 객체의 레이어색상을 " (itoa (fix opG)) "회색으로 바꿨어요"))
            (princ (strcat "\n선택한 객체의 레이어색상을 " (rtos opG 2 2) "회색으로 바꿨어요"))
          );if 종료
       )
      );if 종료
    )
    ((= funcd "CCL")
     (if (= Ccase "CODE")
       (ChangeClr-fromCODE ent gkw "CCL")
       (progn
        (ChangeClr-fromRGB ent 0 trueG "CCL" T)
        (if (IntegerCheck opG)  
          (princ (strcat "\n현재레이어의 색상을 " (itoa (fix opG)) "회색으로 바꿨어요"))
          (princ (strcat "\n현재레이어의 색상을 " (rtos opG 2 2) "회색으로 바꿨어요"))
        );if 종료
       );progn 종료
      );if 종료
    )
    (princ "\n콘드오류 펑션코드확인요망")
  );cond 종료
);defun 종료
;-----------------------------------------------------
; 함수 TheSpoid
(defun TheSpoid (ent refdat funcd / refent flag i ClrCd ref420 RGBstr elydat)
  (setq refent (car refdat))
  (setq flag nil)
  (setq i 0)
  (while (not flag)
    (if (OwnClrCheck refent)
      (progn
        (setq ClrCd (cdr (assoc 62 (entget refent))))
        (if (CodeClrCheck refent)
          (if (= ClrCd 0)
            (progn
              (setq refent (nth i (cadddr refdat)))
              (if (not refent) (setq flag "B"))
              (setq i (1+ i))
            )
            (progn
              (ChangeClr-fromCODE ent ClrCd funcd)
              (setq flag "C")
            )
          )
          (progn
            (setq ref420 (cdr (assoc 420 (entget refent))))
            (setq RGBstr (GetRGBstr ref420))
            (ChangeClr-fromRGB ent ClrCd RGBstr funcd "")
            (setq flag "C")
          )
        )
      )
      (progn
        (setq elydat (GetElayData refent))
        (setq ClrCd (car elydat))
        (if (= (caddr elydat) "CODE")
          (if (= ClrCd 0)
            (progn
              (setq refent (nth i (cadddr refdat)))
              (if (not refent) (setq flag "B"))
              (setq i (1+ i))                
            )
            (progn
              (ChangeClr-fromCODE ent ClrCd funcd)
              (setq flag "C")
            )
          );if 종료
          (progn
            (setq RGBstr (cadr elydat))
            (ChangeClr-fromRGB ent ClrCd RGBstr funcd "")
            (setq flag "C")
          ); progn 종료
        ); if 종료
      ); progn 종료
    ) 
  );while 종료
  (if (= flag "B") (ChangeClr-fromCODE ent 0 funcd))
); defun 종료

;-----------------------------------------------------
; CE 메인명령어설정
;-----------------------------------------------------
(defun c:CE (/ *error* ent in option kw opC kwC trclr refdat opG cmd)
  (setq cmd (getvar "cmdecho"))
  (princ "\n색상을 바꿀 객체를 선택하세요")
  (setq ent (ssget))
  (while (not ent)
    (princ "\n색상을 바꿀 객체를 선택좀 해주세요")
    (setq ent (ssget))
  )
  (setvar "cmdecho" 0)
  (command "undo" "be")
  (repeat (setq in (sslength ent))
    (vla-highlight (vlax-ename->vla-object (ssname ent (setq in (1- in)))) :vlax-true)
  )
  
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (repeat (setq in (sslength ent))
      (vla-highlight (vlax-ename->vla-object (ssname ent (setq in (1- in)))) :vlax-false)
    )
    (command-s "undo" "e")
    (setvar "cmdecho" cmd)
    (princ)
  )
  
  (setvar "cmdecho" cmd)
  (if (not oldcekw) (setq oldcekw "L/B/S/C"))
  (setq option (strcat "\n선택객체의 색상을 바꿔드립죠 [바이레이어(L)/바이블록(B)/스포이드(S)/색상입력(C)] <" oldcekw ">:"))
  (setq kw (strcase (getstring option)))
  (if (or (not kw) (= kw "")) (setq kw oldcekw))
  (while (not (or (= kw "L") (= kw "B") (= kw "S") (= kw "C")))
    (princ "\n제시한 옵션에 없는 키입니다요")
    (setq option "\n선택객체의 색상을 바꿔드립죠 [바이레이어(L)/바이블록(B)/스포이드(S)/색상입력(C)] <L/B/S/C>:")
    (setq kw (strcase (getstring option)))
  )
  (setq oldcekw kw)
  (cond 
    ((= kw "L")
      (progn
        (setvar "cmdecho" 0)
        (command "change" ent "" "p" "c" "bylayer" "")
        (setvar "cmdecho" cmd)
        (princ "\n선택한 객체의 색상을 BYLAYER로 바꿨어요")
      ))
    ((= kw "B")
      (progn
        (setvar "cmdecho" 0)
        (command "change" ent "" "p" "c" "byblock" "")
        (setvar "cmdecho" cmd)
        (princ "\n선택한 객체의 색상을 BYBLOCK으로 바꿨어요")
      ))
    ((= kw "S")
      (progn
        (setq refdat (nentsel "\n색상참조객체 선택 :"))
        (while (not refdat)
          (setq refdat (nentsel "\n색상참조객체를 선택해주셔야합니다 :"))
        )
        (TheSpoid ent refdat "CE")
      ))     
    ((= kw "C")
      (progn
        (setq opC "\n옵션 [색상번호/회색계열(G)/트루컬러(T)] <1~255/G/T>:")
        (setq kwC (strcase (getstring opC)))
        (while 
          (not (or (= kwC "G") (= kwC "T") (= kwC "0") (= kwC "300")
            (and (> (atoi kwC) 0) (<= (atoi kwC) 255)))
          )
          (princ "\n1~255의 정수, 혹은 G, T를 입력해주세요")
          (setq opC
            "\n참고 [빨강(1)/노랑(2)/초록(3)/하늘(4)/파랑(5)/선홍(6)/하양(7)/50회색(8)/25회색(9)/회색계열(G)/트루컬러(T)] <1~255/G/T>:"
          )
          (setq kwC (strcase (getstring opC)))
        )
        (cond                  
          ((= kwC "G")
            (progn
              (setq opG 
                (getreal "\n참고 ['7하양'(0)/'255'(0.01)/'254'(20)/'9'(25)/'253'(40)/'8'(50)/'252'(60)/'251'(61)/'250검정'(100)] <0~100>:")
              )
              (while (or (< opG 0.0) (> opG 100.0))
                (princ "\n0~100 범위 내에서 입력해주세요")
                (setq opG 
                  (getreal "\n참고 ['7하양'(0)/'255'(0.01)/'254'(20)/'9'(25)/'253'(40)/'8'(50)/'252'(60)/'251'(61)/'250검정'(100)] <0~100>:")
                )
              )
              (ChangeClr-GRAY ent opG "CE")
            ))   
          ((= kwC "T")
            (progn
              (setq trclr (getstring "\n트루컬러 입력 <R,G,B>:"))
              (ChangeClr-fromRGB ent 0 trclr "CE" "")
          ))
          ((= kwC "300") (ChangeClr-fromRGB ent 300 "252,252,252" "CE" ""))
          ((= kwC "0") (ChangeClr-fromCODE ent 0 "CE"))
          (T (ChangeClr-fromCODE ent (atoi kwC) "CE"))
        );cond 종료
      ))
  );cond 종료
  (setvar "cmdecho" 0)
  (repeat (setq in (sslength ent))
    (vla-highlight (vlax-ename->vla-object (ssname ent (setq in (1- in)))) :vlax-false)
  )
  (command "undo" "e")
  (setvar "cmdecho" cmd)
  (princ)
);defun 종료
;-----------------------------------------------------
; CL 메인명령어설정
;-----------------------------------------------------
(defun c:CL (/ *error* ent in option kw opC kwC trclr refdat opG cmd)
  (setq cmd (getvar "cmdecho"))
  (princ "\n색상을 바꿀 레이어에 속한 객체를 선택하세요")
  (setq ent (ssget))
  (while (not ent)
    (princ "\n색상을 바꿀 레이어에 속한 객체를 선택좀 해주세요")
    (setq ent (ssget))
  )
  (setvar "cmdecho" 0)
  (command "undo" "be")
  (repeat (setq in (sslength ent))
    (vla-highlight (vlax-ename->vla-object (ssname ent (setq in (1- in)))) :vlax-true)
  )
  
  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (repeat (setq in (sslength ent))
      (vla-highlight (vlax-ename->vla-object (ssname ent (setq in (1- in)))) :vlax-false)
    )
    (command-s "undo" "e")
    (setvar "cmdecho" cmd)
    (princ)
  )
  
  (setvar "cmdecho" cmd)
  (if (not oldclkw) (setq oldclkw "S"))
  (setq option (strcat "\n선택객체의 레이어색상을 바꿔드립죠 [스포이드(S)/색상입력(C)] <" oldclkw ">:"))
  (setq kw (strcase (getstring option)))
  (if (not (or (= kw "S") (= kw "C")))
    (setq kw oldclkw)
  )
  (setq oldclkw kw)
  (cond 
    ((= kw "S")
      (progn
        (setq refdat (nentsel "\n색상참조객체 선택 :"))
        (while (not refdat)
          (setq refdat (nentsel "\n색상참조객체를 선택해주셔야합니다 :"))
        )       
        (TheSpoid ent refdat "CL")
      ))
    ((= kw "C")
      (progn
        (setq opC "\n옵션 [색상번호/회색계열(G)/트루컬러(T)] <1~255/G/T>:")
        (setq kwC (strcase (getstring opC)))
        (while 
          (not (or (= kwC "G") (= kwC "T") (= kwC "0") (= kwC "300")
            (and (> (atoi kwC) 0) (<= (atoi kwC) 255)))
          )
          (princ "\n1~255의 정수, 혹은 G, T를 입력해주세요")
          (setq opC
            "\n참고 [빨강(1)/노랑(2)/초록(3)/하늘(4)/파랑(5)/선홍(6)/하양(7)/50회색(8)/25회색(9)/회색계열(G)/트루컬러(T)] <1~255/G/T>:"
          )
          (setq kwC (strcase (getstring opC)))
        )
        (cond                  
          ((= kwC "G")
            (progn
              (setq opG 
                (getreal "\n참고 ['7하양'(0)/'255'(0.01)/'254'(20)/'9'(25)/'253'(40)/'8'(50)/'252'(60)/'251'(61)/'250검정'(100)] <0~100>:"))
              (while (or (< opG 0.0) (> opG 100.0))
                (princ "\n0~100 범위 내에서 입력해주세요")
                (setq opG 
                  (getreal "\n참고 ['7하양'(0)/'255'(0.01)/'254'(20)/'9'(25)/'253'(40)/'8'(50)/'252'(60)/'251'(61)/'250검정'(100)] <0~100>:")
                )
              )
              (ChangeClr-GRAY ent opG "CL")
            ))   
          ((= kwC "T")
            (progn
              (setq trclr (getstring "\n트루컬러 입력 <R,G,B>:"))
              (ChangeClr-fromRGB ent 0 trclr "CL" "")
          ))
          ((= kwC "300") (ChangeClr-fromRGB ent 300 "252,252,252" "CL" ""))
          ((= kwC "0") (ChangeClr-fromCODE ent 0 "CL"))
          (T (ChangeClr-fromCODE ent (atoi kwC) "CL"))
        );cond 종료
      ))
  );cond 종료
  (setvar "cmdecho" 0)
  (repeat (setq in (sslength ent))
    (vla-highlight (vlax-ename->vla-object (ssname ent (setq in (1- in)))) :vlax-false)
  )
  (command "undo" "e")
  (setvar "cmdecho" cmd)
  (princ)
);defun 종료
;-----------------------------------------------------
; CCL 메인명령어설정
;-----------------------------------------------------
(defun c:CCL (/ *error* option kw opC kwC trclr refdat opG cmd)
  (setq cmd (getvar "cmdecho"))
  (setvar "cmdecho" 0)
  (command "undo" "be")

  ; 에러대응함수 설정
  (defun *error* (msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (command-s "undo" "e")
    (setvar "cmdecho" cmd)
    (princ)
  )  
  
  (setvar "cmdecho" cmd)
  (if (not oldcclkw) (setq oldcclkw "S"))
  (setq option (strcat "\n현재레이어의 색상을 바꿔드립죠 [스포이드(S)/색상입력(C)] <" oldcclkw ">:"))
  (setq kw (strcase (getstring option)))
  (if (not (or (= kw "S") (= kw "C")))
    (setq kw oldcclkw)
  )
  (setq oldcclkw kw)
  (cond 
    ((= kw "S")
      (progn
        (setq refdat (nentsel "\n색상참조객체 선택 :"))
        (while (not refdat)
          (setq refdat (nentsel "\n색상참조객체를 선택해주셔야합니다 :"))
        )       
        (TheSpoid nil refdat "CCL")
      ))
    ((= kw "C")
      (progn
        (setq opC "\n옵션 [색상번호/회색계열(G)/트루컬러(T)] <1~255/G/T>:")
        (setq kwC (strcase (getstring opC)))
        (while 
          (not (or (= kwC "G") (= kwC "T") (= kwC "0") (= kwC "300")
            (and (> (atoi kwC) 0) (<= (atoi kwC) 255)))
          )
          (princ "\n1~255의 정수, 혹은 G, T를 입력해주세요")
          (setq opC
            "\n참고 [빨강(1)/노랑(2)/초록(3)/하늘(4)/파랑(5)/선홍(6)/하양(7)/50회색(8)/25회색(9)/회색계열(G)/트루컬러(T)] <1~255/G/T>:"
          )
          (setq kwC (strcase (getstring opC)))
        )
        (cond                  
          ((= kwC "G")
            (progn
              (setq opG 
                (getreal "\n참고 ['7하양'(0)/'255'(0.01)/'254'(20)/'9'(25)/'253'(40)/'8'(50)/'252'(60)/'251'(61)/'250검정'(100)] <0~100>:")
              )
              (while (or (< opG 0.0) (> opG 100.0))
                (princ "\n0~100 범위 내에서 입력해주세요")
                (setq opG 
                  (getreal "\n참고 ['7하양'(0)/'255'(0.01)/'254'(20)/'9'(25)/'253'(40)/'8'(50)/'252'(60)/'251'(61)/'250검정'(100)] <0~100>:")
                )
              )
              (ChangeClr-GRAY nil opG "CCL")
            ))   
          ((= kwC "T")
            (progn
              (setq trclr (getstring "\n트루컬러 입력 <R,G,B>:"))
              (ChangeClr-fromRGB nil 0 trclr "CCL" "")
          ))
          ((= kwC "300") (ChangeClr-fromRGB nil 300 "252,252,252" "CCL" ""))
          ((= kwC "0") (ChangeClr-fromCODE nil 0 "CCL"))
          (T (ChangeClr-fromCODE nil (atoi kwC) "CCL"))
        );cond 종료
      ))
  );cond 종료
  (setvar "cmdecho" 0)
  (command "undo" "e")
  (setvar "cmdecho" cmd)
  (princ)
);defun 종료