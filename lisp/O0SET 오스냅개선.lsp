;=====================================================
;  O0SET 오스냅개선
;  만든이 김호영 (@hogiyo95)

;  오스냅설정을 마우스 사용없이 할 수 있도록 조정했습니다.

;  O+ 오스냅설정값 추가
;     O=로도 동일하게 작동시킬 수 있습니다.
;     엔터나 스페이스바를 통해 종료시킬 수 있습니다.

;  O- 오스냅설정값 제외
;     엔터나 스페이스바를 통해 종료시킬 수 있습니다.

;  Oi 오스냅 하나만 켜기
;     Osnap Iso

;  Oui Oi이전상태의 오스냅으로 돌려놓기
;     Osnap UnIso

;  O0SET 나만의오스냅기본값(O0)설정 후 리습 생성
;  O0가 쓰여있는 리습은 작업중이던 폴더에 생깁니다.

;  O0 나만의 오스냅기본값으로 회귀시킵니다.

;  제작: 2023.12.05
;=====================================================
;-----------------------------------------------------
; 보조함수설정
;-----------------------------------------------------
; 함수 OSCaseList
(defun OSCaseList (nowos id / onlst onlstB onlstF cslst1 cslst2)
  (setq onlst '(1 2 4 8 16 32 64 128 256 512 1024 2048 4096 8192))
  (setq onlstB (cdr (member id onlst)))
  (setq onlstF (reverse (cdr (member id (reverse onlst)))))
  (setq onlst (append onlstF onlstB))
  (setq cslst1 '(0))
  (foreach yoso onlst
    (setq cslst2 (mapcar '(lambda (x) (+ yoso x)) cslst1))
    (setq cslst1 (append cslst1 cslst2))
  )
  (if (member nowos cslst1) nil T)
)
; 함수 WriteO0lisp
(defun WriteO0lisp (O0mode O0str / mday myear mmonth mtime loginn mycad mcadn file fn)
  (setq mday (getvar 'CDATE))
  (setq myear (fix (/ mday 10000)))
  (setq mday (- mday (* myear 10000)))
  (setq mmonth (fix (/ mday 100)))
  (setq mday (- mday (* mmonth 100)))
  (setq mtime (itoa (fix (* (- mday (fix mday)) 10000))))
  (setq mday (fix mday))
  (setq yy (- myear (* (fix (/ myear 100)) 100)))
  (setq myear (itoa myear))
  (setq mmonth (itoa mmonth))
  (if (= (strlen mmonth) 1)
    (setq mmonth (strcat "0" mmonth))
  )
  (setq mday (itoa mday))
  (if (= (strlen mday) 1)
    (setq mday (strcat "0" mday))
  )
  (while (< (strlen mtime) 4) (setq mtime (strcat "0" mtime)))
  (setq mdstr (strcat myear "." mmonth "." mday))
  (setq yy (itoa yy))
  (setq loginn (getvar 'loginname)) 
  (princ (strcat "\n두구두구! O0 나만의오스냅기본값(" yy mmonth mday "생성).lsp의 작성을 시작합니다."))
  (princ (strcat "\n오늘은 " myear "년 " mmonth "월 " mday "일, 현재시각 " mtime "i"))
  (setq loginn (getvar 'loginname))
  (setq mycad (getvar 'program))
  (cond
    ((= mycad "acad") (setq mcadn "오토캐드"))
    ((= mycad "BRICSCAD") (setq mcadn "브릭스캐드"))
    ((= mycad "ZWCAD") (setq mcadn "ZW캐드"))
    ((= mycad "gcad") (setq mcadn "지스타캐드"))
    ((= mycad "icad") (setq mcadn "캐디안"))
    (T (setq mcadn "캐드 프로그램"))
  ) 
  (vl-load-com)
  (setq file (strcat (getvar 'dwgprefix) "O0 나만의오스냅기본값(" yy mmonth mday "생성).lsp"))
  (setq fn (open file "w"))
  (write-line ";=====================================================" fn)
  (write-line (strcat "; O0 나만의오스냅기본값(" yy mmonth mday "생성).lsp") fn)
  (write-line "; 만들수있도록만든이 김호영 (@hogiyo95)\n" fn)
  (write-line (strcat "; (" loginn ")의 " mcadn "에서 작성한 파일이며,") fn)
  (write-line "; 명령어 O0입력을 통해 나만의 오스냅기본값으로 회귀합니다." fn)
  (write-line "; 이 파일을 적용시, O0의 결과로 다음 값만 켜진상태가 됩니다." fn)
  (write-line (strcat "; ( " O0str ")\n") fn)
  (write-line (strcat "; 생성: " mdstr) fn)         
  (write-line ";=====================================================\n" fn)
  (write-line "(defun c:O0 (/ nowos *error*)" fn)
  (write-line "  (setq nowos (getvar 'OSMODE))" fn)
  (write-line "\n  (defun *error* (msg)" fn)
  (write-line "    (or (wcmatch (strcase msg) \"*BREAK,*CANCEL*,*EXIT*\")" fn)
  (write-line "      (princ (strcat \"\\n**에-러: \" msg \" **\"))" fn)
  (write-line "    )" fn)
  (write-line "    (setvar 'OSMODE nowos)" fn)
  (write-line "    (princ)" fn)
  (write-line "  )\n" fn)
  (write-line (strcat "  (setvar 'OSMODE " (itoa O0mode) ")") fn)
  (write-line "  (princ \"\\n귀하의 오스냅설정을 O0값으로 돌렸습니다.\")" fn)
  (write-line "  (princ)" fn)
  (write-line ")" fn)
  (close fn)
  (startapp "explorer" (getvar 'dwgprefix))
  (princ (strcat "\n현재작업파일 위치(" (getvar 'dwgprefix) ")에서 \"O0 나만의오스냅기본값(" yy mmonth mday "생성).lsp\"를 찾아보세요"))
)
;-----------------------------------------------------
; O+ 메인명령어설정
;-----------------------------------------------------
(defun c:O+ (/ nowos option pokw poname ponum)
  (setq nowos (getvar 'OSMODE))
  (if (> nowos 16383)
    (princ "\n일단 오스냅부터 켜주세요(F3일겁니다)")
    (progn
      (setq option "\n추가할 오스냅을 선택해주시죠 [끝점(E)/중간점(M)/중심(C)/기하중심(G)/노드(D)/사분점(Q)/교차점(I)/연장선(X)/삽입(S)/직교(P)/접점(N)/근처점(R)/가상교차점(A)/평행(L)] <종료는 엔터!>:")
      (setq pokw (strcase (getstring option)))
      (while (not (or (= pokw "") (= pokw "E") (= pokw "M") (= pokw "C") (= pokw "G") (= pokw "D") (= pokw "Q") (= pokw "I") (= pokw "X") (= pokw "S") (= pokw "P") (= pokw "N") (= pokw "R") (= pokw "A") (= pokw "L")))
        (progn
          (princ "\n제시한 옵션에 없는 키입니다요")
          (setq option "\n추가할 오스냅을 선택해주시죠 [끝점(E)/중간점(M)/중심(C)/기하중심(G)/노드(D)/사분점(Q)/교차점(I)/연장선(X)/삽입(S)/직교(P)/접점(N)/근처점(R)/가상교차점(A)/평행(L)] <종료는 엔터!>:")
          (setq pokw (strcase (getstring option)))
        )
      )
      (cond
        ((= pokw "E") (progn (setq poname "끝점") (setq ponum 1)))
        ((= pokw "M") (progn (setq poname "중간점") (setq ponum 2)))
        ((= pokw "C") (progn (setq poname "중심점") (setq ponum 4)))
        ((= pokw "G") (progn (setq poname "기하중심") (setq ponum 1024)))
        ((= pokw "D") (progn (setq poname "노드점") (setq ponum 8)))
        ((= pokw "Q") (progn (setq poname "사분점") (setq ponum 16)))
        ((= pokw "I") (progn (setq poname "교차점") (setq ponum 32)))
        ((= pokw "X") (progn (setq poname "연장선") (setq ponum 4096)))
        ((= pokw "S") (progn (setq poname "삽입점") (setq ponum 64)))
        ((= pokw "P") (progn (setq poname "직교점") (setq ponum 128)))
        ((= pokw "N") (progn (setq poname "접점") (setq ponum 256)))
        ((= pokw "R") (progn (setq poname "근처점") (setq ponum 512)))
        ((= pokw "A") (progn (setq poname "가상교차점") (setq ponum 2048)))
        ((= pokw "L") (progn (setq poname "평행") (setq ponum 8192)))
        ((= pokw "") (princ "\n명령이행완료"))
      )
      (if (/= pokw "")
        (if (OScaseList nowos ponum)
          (progn
            (princ (strcat "\n띠딕! " poname "은 이미 켜져있는 오스냅입니다."))
            (c:O+)
          )
          (progn
            (setq newos (+ nowos ponum))
            (setvar 'OSMODE newos)
            (princ (strcat "\n두둥! 기존 오스냅에 " poname "을 추가했습니다."))
            (c:O+)
          )
        )
      )
    )
  )
  (princ)
)
(defun C:O= () (c:O+))

;-----------------------------------------------------
; O- 메인명령어설정
;-----------------------------------------------------
(defun c:O- (/ nowos option pokw poname ponum)
  (setq nowos (getvar 'OSMODE))
  (if (> nowos 16383)
    (princ "\n일단 오스냅부터 켜주세요(F3일겁니다)")
    (progn
      (setq option "\n제외할 오스냅을 선택해주시죠 [끝점(E)/중간점(M)/중심(C)/기하중심(G)/노드(D)/사분점(Q)/교차점(I)/연장선(X)/삽입(S)/직교(P)/접점(N)/근처점(R)/가상교차점(A)/평행(L)] <종료는 엔터!>:")
      (setq pokw (strcase (getstring option)))
      (while (not (or (= pokw "") (= pokw "E") (= pokw "M") (= pokw "C") (= pokw "G") (= pokw "D") (= pokw "Q") (= pokw "I") (= pokw "X") (= pokw "S") (= pokw "P") (= pokw "N") (= pokw "R") (= pokw "A") (= pokw "L")))
        (progn
          (princ "\n제시한 옵션에 없는 키입니다요")
          (setq option "\n제외할 오스냅을 선택해주시죠 [끝점(E)/중간점(M)/중심(C)/기하중심(G)/노드(D)/사분점(Q)/교차점(I)/연장선(X)/삽입(S)/직교(P)/접점(N)/근처점(R)/가상교차점(A)/평행(L)] <종료는 엔터!>:")
          (setq pokw (strcase (getstring option)))
        )
      )
      (cond
        ((= pokw "E") (progn (setq poname "끝점") (setq ponum 1)))
        ((= pokw "M") (progn (setq poname "중간점") (setq ponum 2)))
        ((= pokw "C") (progn (setq poname "중심점") (setq ponum 4)))
        ((= pokw "G") (progn (setq poname "기하중심") (setq ponum 1024)))
        ((= pokw "D") (progn (setq poname "노드점") (setq ponum 8)))
        ((= pokw "Q") (progn (setq poname "사분점") (setq ponum 16)))
        ((= pokw "I") (progn (setq poname "교차점") (setq ponum 32)))
        ((= pokw "X") (progn (setq poname "연장선") (setq ponum 4096)))
        ((= pokw "S") (progn (setq poname "삽입점") (setq ponum 64)))
        ((= pokw "P") (progn (setq poname "직교점") (setq ponum 128)))
        ((= pokw "N") (progn (setq poname "접점") (setq ponum 256)))
        ((= pokw "R") (progn (setq poname "근처점") (setq ponum 512)))
        ((= pokw "A") (progn (setq poname "가상교차점") (setq ponum 2048)))
        ((= pokw "L") (progn (setq poname "평행") (setq ponum 8192)))
        ((= pokw "") (princ "\n명령이행완료"))
      )
      (if (/= pokw "")
        (if (OScaseList nowos ponum)
          (progn
            (setq newos (- nowos ponum))
            (setvar 'OSMODE newos)
            (princ (strcat "\n두둥! 기존 오스냅에 " poname "을 제외했습니다."))
            (c:O-)
          )
          (progn
            (princ (strcat "\n띠딕! " poname "은 이미 꺼져있는 오스냅입니다."))
            (c:O-)
          )
        )
      )
    )
  )
  (princ)
)

;-----------------------------------------------------
; Oi 메인명령어설정
;-----------------------------------------------------
(defun c:Oi (/ nowos option pokw poname ponum *error*)
  (setq nowos (getvar 'OSMODE))
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*")
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (setvar 'OSMODE nowos)
    (princ)
  )
  
  (if (> nowos 16383)
    (princ "\n일단 오스냅부터 켜주세요(F3일겁니다)")
    (progn
      (setq option "\n고립시킬 오스냅을 선택해주시죠 [끝점(E)/중간점(M)/중심(C)/기하중심(G)/노드(D)/사분점(Q)/교차점(I)/연장선(X)/삽입(S)/직교(P)/접점(N)/근처점(R)/가상교차점(A)/평행(L)] <>:")
      (setq pokw (strcase (getstring option)))
      (while (not (or (= pokw "") (= pokw "E") (= pokw "M") (= pokw "C") (= pokw "G") (= pokw "D") (= pokw "Q") (= pokw "I") (= pokw "X") (= pokw "S") (= pokw "P") (= pokw "N") (= pokw "R") (= pokw "A") (= pokw "L")))
        (progn
          (princ "\n제시한 옵션에 없는 키입니다요")
          (setq option "\n고립시킬 오스냅을 선택해주시죠 [끝점(E)/중간점(M)/중심(C)/기하중심(G)/노드(D)/사분점(Q)/교차점(I)/연장선(X)/삽입(S)/직교(P)/접점(N)/근처점(R)/가상교차점(A)/평행(L)] <>:")
          (setq pokw (strcase (getstring option)))
        )
      )
      (cond
        ((= pokw "E") (progn (setq poname "끝점") (setq ponum 1)))
        ((= pokw "M") (progn (setq poname "중간점") (setq ponum 2)))
        ((= pokw "C") (progn (setq poname "중심점") (setq ponum 4)))
        ((= pokw "G") (progn (setq poname "기하중심") (setq ponum 1024)))
        ((= pokw "D") (progn (setq poname "노드점") (setq ponum 8)))
        ((= pokw "Q") (progn (setq poname "사분점") (setq ponum 16)))
        ((= pokw "I") (progn (setq poname "교차점") (setq ponum 32)))
        ((= pokw "X") (progn (setq poname "연장선") (setq ponum 4096)))
        ((= pokw "S") (progn (setq poname "삽입점") (setq ponum 64)))
        ((= pokw "P") (progn (setq poname "직교점") (setq ponum 128)))
        ((= pokw "N") (progn (setq poname "접점") (setq ponum 256)))
        ((= pokw "R") (progn (setq poname "근처점") (setq ponum 512)))
        ((= pokw "A") (progn (setq poname "가상교차점") (setq ponum 2048)))
        ((= pokw "L") (progn (setq poname "평행") (setq ponum 8192)))
      )
      (setvar 'OSMODE ponum)
      (setq OS4Oui nowos); 전역변수설정
      (princ (strcat "\n두둥! " poname "오스냅을 고립시켰습니다."))
    )
  )
  (princ)
)
;-----------------------------------------------------
; Oui 메인명령어설정
;-----------------------------------------------------
(defun c:Oui ()
  (if OS4Oui
    (progn (setvar 'OSMODE OS4Oui) (princ "\n오스냅을 원상복구했습니다."))
    (princ "\n기존 오스냅이 기억나지 않습니다;;")
  )
  (setq OS4Oui nil)
  (princ)
)
;-----------------------------------------------------
; O0SET 메인명령어설정
;-----------------------------------------------------
(defun C:O0SET (/ nowos option nowstr o0kw)
  (setq nowos (getvar 'OSMODE))
  (if (> nowos 16383)
    (princ "\n일단 오스냅부터 켜주세요(F3일겁니다)")
    (progn  
      (setq option ")입니다. 이 값으로 O0를 셋팅해드리면 될까요? [예(Y)/아니오(N)] <Y/N>:")
      (setq nowstr "")
      (if (OScaseList nowos 8192) (setq nowstr (strcat "평행 " nowstr)))
      (if (OScaseList nowos 2048) (setq nowstr (strcat "가상교차점 " nowstr)))
      (if (OScaseList nowos 512) (setq nowstr (strcat "근처점 " nowstr)))
      (if (OScaseList nowos 256) (setq nowstr (strcat "접점 " nowstr)))
      (if (OScaseList nowos 128) (setq nowstr (strcat "직교점 " nowstr)))
      (if (OScaseList nowos 64) (setq nowstr (strcat "삽입점 " nowstr)))
      (if (OScaseList nowos 4096) (setq nowstr (strcat "연장선 " nowstr)))
      (if (OScaseList nowos 32) (setq nowstr (strcat "교차점 " nowstr)))
      (if (OScaseList nowos 16) (setq nowstr (strcat "사분점 " nowstr)))
      (if (OScaseList nowos 8) (setq nowstr (strcat "노드점 " nowstr)))
      (if (OScaseList nowos 1024) (setq nowstr (strcat "기하중심 " nowstr)))
      (if (OScaseList nowos 4) (setq nowstr (strcat "중심점 " nowstr)))
      (if (OScaseList nowos 2) (setq nowstr (strcat "중간점 " nowstr)))
      (if (OScaseList nowos 1) (setq nowstr (strcat "끝점 " nowstr)))
      (if (= nowos 0) 
        (setq option (strcat "모든 오스냅이 꺼진 상태" option))
        (setq option (strcat "현재 켜진 오스냅은 ( " nowstr option))
      )
      (setq o0kw (strcase (getstring option)))
      (if (= o0kw "Y") (WriteO0lisp nowos nowstr) (princ "\n옥께이~ 준비되면 다시불러주세요"))
    )
  )
  (princ)
)

