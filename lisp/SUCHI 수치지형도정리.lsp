;=====================================================
;  SUCHI 수치지형도 레이어정리리습
;  만든이 김호영 (@hogiyo95)

;  수치지형도의 레이어정보를 확인하여 
;  같은 계열의 레이어끼리 합치고 잡다한 정보를 삭제합니다.
;  이미 1,000배를 해뒀는지 확인하고, 축척 튀기기 옵션을 지원합니다.
;  국토정보플랫폼에서 다운받은 수치지형도 dxf파일을 기준으로 합니다.
;  'SUCHI'를 입력하면 작동합니다.

;  'SUCHILAYON'과 'SUCHILAYOFF'를 통해 정리된 레이어를 켜고 끌 수 있습니다.

;  제작: 2023.11.27
;=====================================================

; 작동과정 (명령창 "SUCHI" 입력)
    ; 과정01. 현재 레이어 0으로 만들기
    ; 과정02. 모든 객체의 모든 특성 기본값으로 만들기
    ; 과정03. 필요한 라인타입 확충
    ; 과정04. 소스레이어 찾고 없으면 만들기
    ; 과정05. 소스레이어 이름바꾸기
    ; 과정06. 레이어 특성 수정하기
    ; 과정07. 레이어 병합하기
    ; 과정08. 잡다한 정보 지우기
    ; 과정09. 퍼지 및 리젠
    ; 과정10. 스케일과 선축척 1,000배 튀기기 옵션
    ; 과정11. 일부 레이어끄기 옵션

;-----------------------------------------------------
; 함수설정
;-----------------------------------------------------
;   함수01. LineTypeSecure 필요한 라인타입 확충하기
(defun LineTypeSecure (/ file fn lt5M2P5def lt25M3A3M3A3M3def lt3M1def lt10M5def exprt)
  (vl-load-com)
  (setq file (strcat (getvar 'dwgprefix) (vl-filename-base (getvar 'dwgname)) "_mylt.lin"))
  (setq fn (open file "w"))
  (setq exprt (getvar 'expert))
  (setq lt5M2P5def 
   (strcat "\n*5M2P5,_____   _____" "\nA,5,-2.5")
  );setq 종료
  (setq lt25M3A3M3A3M3def 
   (strcat "\n*25M3A3M3A3M3,_____ _ _ _____" "\nA,25,-3,3,-3,3,-3")
  );setq 종료
  (setq lt3M1def 
   (strcat "\n*3M1,___ ___ ___" "\nA,3,-1")
  );setq 종료
  (setq lt10M5def 
   (strcat "\n*10M5,____  ____" "\nA,10,-5")
  );setq 종료

  (write-line lt5M2P5def fn)
  (write-line lt25M3A3M3A3M3def fn)
  (write-line lt3M1def fn)
  (write-line lt10M5def fn)
  (close fn)

  (setvar 'expert 5)
  (setvar "cmdecho" 0)
  (if (not (tblsearch "ltype" "*5M2P5"))
    (command "._-linetype" "load" "*" file "")
    (command "._-linetype" "reload" "*" file "")
  );if 종료
  (if (not (tblsearch "ltype" "*25M3A3M3A3M3"))
    (command "._-linetype" "load" "*" file "")
    (command "._-linetype" "reload" "*" file "")
  );if 종료
  (if (not (tblsearch "ltype" "*3M1"))
    (command "._-linetype" "load" "*" file "")
    (command "._-linetype" "reload" "*" file "")
  );if 종료
  (if (not (tblsearch "ltype" "*10M5"))
    (command "._-linetype" "load" "*" file "")
    (command "._-linetype" "reload" "*" file "")
  );if 종료
  (setvar 'expert exprt)
  (vl-file-delete file)
  (setvar "cmdecho" 1)
  (princ "필요라인타입 확충완료")
  (princ)
);함수01 defun 종료
;-----------------------------------------------------
;   함수02. SEEKnMAKE-LAYERS 레이어 찾고 없으면 만들기
(defun SEEKnMAKE-LAYERS (sLYlst)
  (foreach yoso sLYlst
    (if (not (tblsearch "layer" yoso))
      (vla-add (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))) yoso)
    );if 종료
  );foreach 종료
);함수02 defun 종료
;-----------------------------------------------------
;   함수03. RENAME-LAYER 레이어이름변경
(defun RENAME-LAYER (sname nname)
  (vla-put-Name (vla-item (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))) sname) nname)
  (princ (strcat "\n" nname "(으)로 레이어 이름바꾸는중!"))
);함수03 defun 종료
;----------------------------------------------------- 
;   함수04. CHANGE-LAYERprop 레이어특성변경
(defun CHANGE-LAYERprop (sLYlst color lintyp / yosLAY)
  (foreach yoso sLYlst
    (if (tblsearch "layer" yoso)
      (progn
        (setq yosLAY (vla-item (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))) yoso))
        (vla-put-Color yosLAY color)
        (vla-put-Linetype yosLAY lintyp)
      );progn 종료
    );if 종료
  );foreach 종료
  (princ (strcat "\n색상 " (itoa color) ", 라인타입 " lintyp "로 레이어 특성바꾸는중!"))
);함수04 defun 종료
;-----------------------------------------------------
;   함수05. MERGE-serialLAYERS 레이어병합
(defun MERGE-serialLAYERS (sLYlst absLay)
  (vla-get-layers (vla-get-activedocument (vlax-get-acad-object)))
  (foreach yoso sLYlst
    (if (tblsearch "layer" yoso)
      (progn
        (setvar "cmdecho" 0)
        (command "_-laymrg" "n" yoso "" "n" absLay "y")
        (setvar "cmdecho" 1)
        (princ (strcat "\n" absLay "에 레이어 병합하는중!"))
      );progn종료
    );if 종료
  );foreach 종료
);함수05 defun 종료
;-----------------------------------------------------
;   함수06. DeleteENTITY-byPattern 필요한 정보만 남기고 지우기
(defun DeleteENTITY-byPattern (patt / delss delLay i delent)
  (setq delss (ssget "X" (list (cons 8 patt))))
  (setq delLay 0)
  (if delss
    (progn
      (setq i 0)
      (repeat (sslength delss)
        (setq delent (ssname delss i))
        (entdel delent)
        (setq i (1+ i))
      );repeat 종료
      (setq delLay (sslength delss))
      (princ (strcat "\n필요없는 친구들 " (itoa delLay) "개를 삭제!"))  
    )
    (princ "\n지울만한 친구들이 없네요")
  );if 종료
);함수06 defun 종료
;-----------------------------------------------------
;   함수07. SuchiWide-Check 수치지형도 도면크기확인하기
(defun SuchiWide-Check (Refdst / SELpat Xdst i patss yoso leftD rightD yosdat)
  (setq SELpat "sch##*")
  (setq Xdst Refdst)
  (setq patss (ssget "X" (list (cons 8 SELpat))))
  (if patss
    (progn
      (setq yoso (ssname patss 0))
      (setq leftD (cadr (assoc 10 (entget yoso))))
      (setq rightD leftD)

      (setq i 0)
      (repeat (1- (sslength patss))
        (setq i (1+ i))
        (setq yoso (ssname patss i))
        (setq yosdat (cadr (assoc 10 (entget yoso))))
        (if (< yosdat leftD) (setq leftD yosdat))
        (if (> yosdat rightD) (setq rightD yosdat))
      );시작점확인 repeat 종료

      (setq Xdst (abs (- rightD leftD)))
      (princ (strcat "\n수치지형도의 너비는 " (rtos Xdst 2 2) " !!")) 
    );progn 종료
    (princ "\n선택 집합이 비어서 반환값은 nil")
  );if 종료
  (if (< Xdst Refdst) T)
);함수07defun 종료
;-----------------------------------------------------
;   함수08. Layoff-operate 레이어 끄기
(defun Layoff-operate (offlst)
  (foreach yoso offlst
    (if (tblsearch "layer" yoso)
      (vl-cmdf "_-layer" "OFF" yoso "")
    );if 종료
  );foreach 종료
);함수08 defun 종료
;-----------------------------------------------------
;   함수09. Layon-operate 레이어 끄기
(defun Layon-operate (onlst)
  (foreach yoso onlst
    (if (tblsearch "layer" yoso)
      (vl-cmdf "_-layer" "ON" yoso "")
    );if 종료
  );foreach 종료
);함수08 defun 종료
;-----------------------------------------------------
;   함수10. SUCHILAYOFF 과도한 레이어 끄기
(defun c:SUCHILAYOFF (/ *error* OL cmd)
  (setq cmd (getvar "cmdecho"))
  (setvar "cmdecho" 0)
  (command "undo" "be")
  
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar "cmdecho" 0)
    (command-s "undo" "e")
    (setvar "cmdecho" cmd)
    (princ)
  )
  
  (setq OL '("sch02표고점" "sch13행정경계" "sch14철도부지경계" "sch15갯벌모래습지" 
              "sch24도로중심선" "sch32지하차도" "sch34지하도" "sch35선착시설" 
              "sch63제방옹벽상단" "sch64제방옹벽하단" "sch03등표고수치" "sch25정거장" 
              "sch66지하환기구" "sch67세류건천" "sch68화단" "sch16문화재보호구역" 
              "sch17국토계획관련지역" "sch18지적기준점" "sch61담장")
  )
  (Layoff-operate OL)
  (command "undo" "e")
  (setvar "cmdecho" cmd)
  (princ "\n두둥탁")
  (princ)
)
;-----------------------------------------------------
;   함수11. SUCHILAYON 수치지형도레이어 모두켜기
(defun c:SUCHILAYON (/ *error* OL cmd)
  (setq cmd (getvar "cmdecho"))
  (setvar "cmdecho" 0)
  (command "undo" "be")
  
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar "cmdecho" 0)
    (command-s "undo" "e")
    (setvar "cmdecho" cmd)
    (princ)
  )
  
  (setq OL '("sch02표고점" "sch13행정경계" "sch14철도부지경계" "sch15갯벌모래습지" 
             "sch24도로중심선" "sch32지하차도" "sch34지하도" "sch35선착시설" 
             "sch43가건물" "sch44탑" "sch51철로" "sch52도로표식" "sch61담장" 
             "sch63제방옹벽상단" "sch64제방옹벽하단" "sch03등표고수치" "sch25정거장" 
             "sch66지하환기구" "sch67세류건천" "sch68화단" "sch16문화재보호구역" 
             "sch17국토계획관련지역" "sch18지적기준점" "sch01등고" "sch11수계" 
             "sch12경지계" "sch16문화재보호구역" "sch21도로" "sch22인도" 
             "sch23소로" "sch31고가차도" "sch33교량" "sch41건물" 
             "sch42지하도입구" "sch62계단" "sch65성벽" "sch71도곽")
  )
  (Layon-operate OL)
  (command "undo" "e")
  (setvar "cmdecho" cmd)
  (princ "\n두둥탁")
  (princ)
)
;-----------------------------------------------------
; 메인명령어설정
;-----------------------------------------------------
(defun c:SUCHI (/ *error* cmd entall sLYlst PlOp1 PlOp2 kw1 kw2 OL UD)
  (princ "\n수치지형도 정리 명령접수!")
  (setq cmd (getvar "cmdecho"))
  (setvar "cmdecho" 0)
  (setq UD nil)
  (setq ZW nil)
  (command "undo" "be")
  (setq UD T)
  (setvar "cmdecho" 1)
  
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar "cmdecho" 0)
    (if UD (command-s "undo" "e"))
    (setvar "cmdecho" cmd)
    (princ)
  )
  
  ; 과정01. 현재 레이어 0으로 만들기
  (setvar 'CLAYER "0")
  (princ "\n과정01: 현재 레이어 0으로 설정완료")

  ; 과정02. 모든 객체의 모든 특성 기본값으로 만들기
  (setq entall (ssget "X" (list (cons 8 "[ABCDEFGH]0######"))))
  (if entall
    (progn
      (setvar "cmdecho" 0)
      (command "_.CHPROP" entall "" "C" "BYLAYER" "")
      (princ "\n모든 객체 색상 ByLayer로 변경완료")
      (command "_.CHPROP" entall "" "LW" "BYLAYER" "")
      (princ "\n모든 객체 선가중치 ByLayer로 변경완료")
      (command "_.CHPROP" entall "" "LT" "BYLAYER" "")
      (princ "\n모든 객체 선종류 ByLayer로 변경완료")
      (command "_.CHPROP" entall "" "LTSCALE" "1" "")
      (princ "\n모든 객체 선축척 1로 변경완료")
      (setvar "cmdecho" 1)
    );progn 종료
    (princ "\n빈 도면입니다.")
  );if 종료
  (princ "\n과정02: 모든 객체의 모든 특성 기본값으로 세팅완료")

  ; 과정03. 필요한 라인타입 확충
  (LineTypeSecure)
  (princ "\n과정03: 필요한 라인타입 확충완료")

  ; 과정04. 레이어 찾고 없으면 만들기
  (princ "\nsch0x 등고 레이어 찾고 만드는중!")
  (setq sLYlst '("F0017111" "F0027217" "F0027132"))
  (SEEKnMAKE-LAYERS sLYlst)
  (princ "\nsch1x 경계 레이어 찾고 만드는중!")
  (setq sLYlst '("E0032111" "D0015112" "G0018115" "G0038215" 
                "A0160024" "G0022311" "G0038231" "H0027331")
  )
  (SEEKnMAKE-LAYERS sLYlst)
  (princ "\nsch2x 도로 레이어 찾고 만드는중!")
  (setq sLYlst '("A0013112" "A0033324" "A0023119" "A0023212" 
                "A0131122")
  )
  (SEEKnMAKE-LAYERS sLYlst)
  (princ "\nsch3x 입체도로 레이어 찾고 만드는중!")
  (setq sLYlst '("A0093351" "A0093352" "A0073340" "C0453322" 
                "C0032254")
  )
  (SEEKnMAKE-LAYERS sLYlst)
  (princ "\nsch4x 건물 레이어 찾고 만드는중!")
  (setq sLYlst '("B0014111" "A0151224" "B0014118" "C0346225"))
  (SEEKnMAKE-LAYERS sLYlst)
  (princ "\nsch5x 도로표식 레이어 찾고 만드는중!")
  (setq sLYlst '("A0151116" "A0043325"))
  (SEEKnMAKE-LAYERS sLYlst)
  (princ "\nsch6x 지물 레이어 찾고 만드는중!")
  (setq sLYlst '("B0024122" "C0393323" "F0047224" "D0023371" 
                "F0047225" "C0325315" "C0476355" "E0022112")
  )
  (SEEKnMAKE-LAYERS sLYlst)
  (princ "\nsch7x 도곽 레이어 찾고 만드는중!")
  (setq sLYlst '("H0017334"))
  (SEEKnMAKE-LAYERS sLYlst)
  (princ "\n과정04: 레이어 찾고 없으면 만들기 완료")

  ; 과정05. 레이어 이름바꾸기
  ;sch0x 등고
  (RENAME-LAYER "F0017111" "sch01등고")
  (RENAME-LAYER "F0027217" "sch02표고점")
  (RENAME-LAYER "F0027132" "sch03등표고수치")
  ;sch1x 경계
  (RENAME-LAYER "E0032111" "sch11수계")
  (RENAME-LAYER "D0015112" "sch12경지계")
  (RENAME-LAYER "G0018115" "sch13행정경계")
  (RENAME-LAYER "A0160024" "sch14철도부지경계")
  (RENAME-LAYER "G0022311" "sch15갯벌모래습지")
  (RENAME-LAYER "G0038231" "sch16문화재보호구역")
  (RENAME-LAYER "G0038215" "sch17국토계획관련지역")
  (RENAME-LAYER "H0027331" "sch18지적기준점")
  ; sch2x 도로
  (RENAME-LAYER "A0013112" "sch21도로")
  (RENAME-LAYER "A0033324" "sch22인도")
  (RENAME-LAYER "A0023119" "sch23소로")
  (RENAME-LAYER "A0023212" "sch24도로중심선")
  (RENAME-LAYER "A0131122" "sch25정거장")
  ; sch3x 입체도로
  (RENAME-LAYER "A0093351" "sch31고가차도")
  (RENAME-LAYER "A0093352" "sch32지하차도")
  (RENAME-LAYER "A0073340" "sch33교량")
  (RENAME-LAYER "C0453322" "sch34지하도")
  (RENAME-LAYER "C0032254" "sch35선착시설")
  ; sch4x 건물
  (RENAME-LAYER "B0014111" "sch41건물")
  (RENAME-LAYER "A0151224" "sch42지하도입구")
  (RENAME-LAYER "B0014118" "sch43가건물")
  (RENAME-LAYER "C0346225" "sch44탑및구조물")
  ; sch5x 도로표식
  (RENAME-LAYER "A0151116" "sch51철로")
  (RENAME-LAYER "A0043325" "sch52도로표식")
  ; sch6x 지물
  (RENAME-LAYER "B0024122" "sch61담장")
  (RENAME-LAYER "C0393323" "sch62계단")
  (RENAME-LAYER "F0047224" "sch63제방옹벽상단")
  (RENAME-LAYER "F0047225" "sch64제방옹벽하단")
  (RENAME-LAYER "C0325315" "sch65성벽")
  (RENAME-LAYER "C0476355" "sch66지하환기구")
  (RENAME-LAYER "E0022112" "sch67세류건천")
  (RENAME-LAYER "D0023371" "sch68화단")
  ; sch7x 도곽
  (RENAME-LAYER "H0017334" "sch71도곽")
  (princ "\n과정05: 레이어 이름바꾸기 완료")

  ; 과정06. 레이어 특성 수정하기
  (CHANGE-LAYERprop '("sch01등고" "sch02표고점") 30 "CONTINUOUS")
  (CHANGE-LAYERprop '("sch11수계") 5 "CONTINUOUS")
  (CHANGE-LAYERprop '( "sch51철로" "sch52도로표식" "sch03등표고수치") 9 "CONTINUOUS")
  (CHANGE-LAYERprop '("sch13행정경계" "sch14철도부지경계") 252 "25M3A3M3A3M3")
  (CHANGE-LAYERprop '("sch16문화재보호구역" "sch17국토계획관련지역") 12 "25M3A3M3A3M3")
  (CHANGE-LAYERprop '("sch15갯벌모래습지") 5 "10M5")
  (CHANGE-LAYERprop '("sch67세류건천") 5 "5M2P5")
  (CHANGE-LAYERprop '("sch21도로" "sch31고가차도") 1 "CONTINUOUS")
  (CHANGE-LAYERprop '("sch22인도" "sch18지적기준점") 6 "CONTINUOUS")
  (CHANGE-LAYERprop '("sch23소로" "sch32지하차도") 1 "5M2P5")
  (CHANGE-LAYERprop '("sch24도로중심선") 252 "10M5")
  (CHANGE-LAYERprop '("sch33교량" "sch35선착시설" "sch71도곽") 7 "CONTINUOUS")
  (CHANGE-LAYERprop '("sch34지하도") 7 "3M1")
  (CHANGE-LAYERprop '("sch41건물" "sch42지하도입구") 8 "CONTINUOUS")
  (CHANGE-LAYERprop '("sch43가건물" "sch44탑및구조물" "sch25정거장") 8 "3M1")
  (CHANGE-LAYERprop '("sch61담장" "sch65성벽") 3 "CONTINUOUS")
  (CHANGE-LAYERprop '("sch62계단" "sch63제방옹벽상단" "sch64제방옹벽하단") 4 "CONTINUOUS")
  (CHANGE-LAYERprop '("sch12경지계" "sch66지하환기구" "sch68화단") 9 "3M1")

  (princ "\n과정06: 레이어 특성 수정하기 완료")

  ; 과정07. 레이어 병합하기
  ; sch0x 등고
  (setq sLYlst '("F0010000" "F0017110" "F0017111" "F0017112" 
                "F0017113" "F0017114" "F0017120" "F0017121" 
                "F0017122" "F0017123" "F0017124" "E0082123")
  )
  (MERGE-serialLAYERS sLYlst "sch01등고")
  (setq sLYlst '("F0020000"))
  (MERGE-serialLAYERS sLYlst "sch02표고점")
  (setq sLYlst '("F0017131"))
  (MERGE-serialLAYERS sLYlst "sch03등표고수치")

  ; sch1x 경계
  (setq sLYlst '("E0010001" "E0082120" "E0062271" "E0062273" 
                "E0080000" "E0082121" "E0082122" "E0052114" 
                "C0380110" "G0022318" "G0022317" "G0022316" 
                "G0022315")
  )
  (MERGE-serialLAYERS sLYlst "sch11수계")
  (setq sLYlst '("D0010000" "D0015112" "D0040001" "G0022314" 
                "C0136358")
  )
  (MERGE-serialLAYERS sLYlst "sch12경지계")
  (setq sLYlst '("G0018111" "G0018112" "G0018113" "G0018114" 
                "G0018116" "G0018118" "G0018119")
  )
  (MERGE-serialLAYERS sLYlst "sch13행정경계")
  (setq sLYlst '("G0022312" "G0022313"))
  (MERGE-serialLAYERS sLYlst "sch15갯벌모래습지")

  ; sch2x 도로
  (setq sLYlst '("A0010000" "A0013110" "A0013111" "A0013112" 
                "A0013113" "A0013114" "A0013115" "A0013116" 
                "A0013117" "A0013118" "A0013130" "A0013131" 
                "A0013132" "A0013133" "A0013134" "A0013135" 
                "A0013136" "A0013137" "A0013140" "A0013141" 
                "A0013142" "A0013143" "A0013144" "A0013145" 
                "A0013146" "A0013147" "C0430230")
  )
  (MERGE-serialLAYERS sLYlst "sch21도로")
  (setq sLYlst '("A0033320" "A0033327"))
  (MERGE-serialLAYERS sLYlst "sch22인도")
  (setq sLYlst '("A0020000" "A0023210" "A0023211" "A0023213" 
                "A0023214" "A0023215" "A0023216" "A0023217" 
                "A0171119")
  )
  (MERGE-serialLAYERS sLYlst "sch24도로중심선")

  ; sch3x 입체도로
  (setq sLYlst '("A0013122" "A0110020"))
  (MERGE-serialLAYERS sLYlst "sch32지하차도")
  (setq sLYlst '("A0063321" "A0070000" "A0073341" "A0073342" 
                "A0073343" "A0071210" "A0071211" "A0071212" 
                "A0151118")
  )
  (MERGE-serialLAYERS sLYlst "sch33교량")
  (setq sLYlst '("A0071213"))
  (MERGE-serialLAYERS sLYlst "sch34지하도")
  (setq sLYlst '("C0025336" "C0080000" "C0082250" "C0082253" 
                "C0082251" "C0082252")
  )
  (MERGE-serialLAYERS sLYlst "sch35선착시설")

  ; sch4x 건물
  (setq sLYlst '("B0014110" "B0014112" "B0014113" "B0014114" 
                "B0014115" "A0151220")
  )
  (MERGE-serialLAYERS sLYlst "sch41건물")
  (setq sLYlst '("C0463374"))
  (MERGE-serialLAYERS sLYlst "sch42지하도입구")
  (setq sLYlst '("B0014116" "B0014117"))
  (MERGE-serialLAYERS sLYlst "sch43가건물")
  (setq sLYlst '("C0346220" "C0340032" "C0346226" "C025336" 
                "C0186115" "C0536117")
  )
  (MERGE-serialLAYERS sLYlst "sch44탑및구조물")

  ; sch5x 도로표식
  (setq sLYlst '("A0151110" "A0151111" "A0151112" "A0151114" 
                "A0151121" "A0151123" "A0191221")
  )
  (MERGE-serialLAYERS sLYlst "sch51철로")
  (setq sLYlst '("C0523121" "A0053326"))
  (MERGE-serialLAYERS sLYlst "sch52도로표식")

  ; sch6x 지물
  (setq sLYlst '("B0020000" "B0024120" "B0024121" "B0024123" 
                "B0024124" "B0024125" "B0024126" "C0536111" 
                "C0536112" "C0536113" "C0536114" "C0062243")
  )
  (MERGE-serialLAYERS sLYlst "sch61담장")
  (setq sLYlst '("C0390000" "C0390130"))
  (MERGE-serialLAYERS sLYlst "sch62계단")
  (setq sLYlst '("F0047226" "F0037221" "C0052231" "C0052223" 
                "C0052221" "C0052213" "C0052211" "C0012216")
  )
  (MERGE-serialLAYERS sLYlst "sch63제방옹벽상단")
  (setq sLYlst '("F0047227" "F0037223" "C0052232" "C0052224" 
                "C0052222" "C0052214" "C0052212" "C0012217")
  )
  (MERGE-serialLAYERS sLYlst "sch64제방옹벽하단")
  (setq sLYlst '("C0471223" "C0471220"))
  (MERGE-serialLAYERS sLYlst "sch66지하환기구")
  (setq sLYlst '("E0022113"))
  (MERGE-serialLAYERS sLYlst "sch67세류건천")
  (princ "\n과정07: 레이어 병합하기 완료")

  ; 과정08. 잡다한 정보 지우기
  (DeleteENTITY-byPattern "[ABCDEFGH]0######*")
  (princ "\n과정08: 잡다한 정보 지우기 완료")

  ; 과정09. 퍼지 및 리젠
  (setvar "cmdecho" 0)
  (command "_-PURGE" "A" "*" "N")
  (command "_REGEN")
  (command "undo" "e")
  (setq UD nil)
  (setvar "cmdecho" 1)
  (princ "\n과정09: 퍼지 및 리젠 완료")
  
  ; 과정10. 스케일과 선축척 1,000배 튀기기 옵션
  (setvar "cmdecho" 0)
  (command "undo" "be")
  (setvar "cmdecho" 1)
  (setq UD T)
  (if (SuchiWide-Check 300000.0); m단위도면으로 추정되면 옵션제시
    (progn
      (setq PlOp1 "\n도면이 m단위인것 같은데, 1,000배 튀겨드려요?[예(Y)/아니오(N)] <Y/N>:")
      (setq kw1 (strcase (getstring PlOp1))) ; 사용자 입력값을 받고 소문자로 변환
      (if kw1
        (if (or (= kw1 "Y") (= kw1 "")); "", "Y"또는 "y"가 입력된 경우
          (progn
            (setvar "cmdecho" 0)
            (command "_scale" (ssget "X" (list (cons 8 "sch##*"))) "" "0,0" "1000")
            (command "_Zoom" "O" (ssget "X" (list (cons 8 "sch##*"))) "")
            (command "_ltscale" "1000")
            (command "_REGEN")
            (setvar "cmdecho" cmd)
            (princ "\n스케일과 선축척을 1,000배 튀겨드렸어요")
          );progn 종료
          (princ "\n라져"); 그 외의 입력
        )
      );if 종료
    );T일 경우 progn 종료
    (progn
      (setq PlOp1 "\n이미 1,000배 해놓으셨나봐요? 선축척도 맞춰드려요?[예(Y)/아니오(N)] <Y/N>:")
      (setq kw1 (strcase (getstring PlOp1)))
      (if kw1
        (if (or (= kw1 "Y") (= kw1 "")); "", "Y"또는 "y"가 입력된 경우
          (progn
            (setvar "cmdecho" 0)
            (command "_ltscale" "1000")
            (command "_REGEN")
            (setvar "cmdecho" cmd)
            (princ "\n선축척을 1,000으로 했어요")
          );progn 종료
          (princ "\n라져"); 그 외의 입력
        )
      );if 종료
    );nil일 경우 progn 종료
  );if 종료
  (setvar "cmdecho" 0)
  (command "undo" "e")
  (setq UD nil)
  (setvar "cmdecho" 1)
  (princ "\n과정10: 스케일과 선축척 1,000배 튀기기 옵션 제시완료")
  
    ; 과정11. 일부 레이어끄기 옵션
  (setvar "cmdecho" 0)
  (command "undo" "be")
  (setq UD T)
  (setvar "cmdecho" 1)
  (setq OL '("sch02표고점" "sch13행정경계" "sch14철도부지경계" "sch15갯벌모래습지" 
          "sch24도로중심선" "sch32지하차도" "sch34지하도" "sch35선착시설" 
          "sch63제방옹벽상단" "sch64제방옹벽하단" "sch03등표고수치" "sch25정거장" 
          "sch66지하환기구" "sch67세류건천" "sch68화단" "sch16문화재보호구역" 
          "sch17국토계획관련지역" "sch18지적기준점" "sch61담장")
  )
  (setq PlOp2 "\n레이어 더 정리해드려요?[예(Y)/아니오(N)] <Y/N>:")
  (setq kw2 (strcase (getstring PlOp2))) ; 사용자 입력값을 받고 소문자로 변환
  (setvar "cmdecho" 0)
  (if (or (= kw2 "Y") (= kw2 "")) (Layoff-operate OL))
  (command "undo" "e")
  (setq UD nil)
  (setvar "cmdecho" cmd)
  (princ "\n수치지형도 정리 완료!\nSUCHILAYON과 SUCHILAYOFF로 다시 켜고끄실수 있습니다.")
  (princ)
); defun 종료