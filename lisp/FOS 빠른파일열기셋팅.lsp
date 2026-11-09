;=====================================================
; FOS 빠른파일열기셋팅
; 만든이 김호영 (@hogiyo95)

; Fast Open Setting
; 현재 캐드프로그램에서 열려있는 파일을 확인하고
; 그 경로를 수집하여, 바탕화면에 이 파일들을
; 한 번에 열 수 있는 리습을 생성합니다.
; 캐드를 열고 생성된 리습을 로드 후, 
; "FOP"를 입력하시면 파일들이 모두 열립니다.
; 읽기전용모드로 열려있던 파일은 읽기전용으로 엽니다.

; 제작: 2024.05.03
;=====================================================
; 함수 BackslashDatch
(defun BackslashDatch (blabla / ulaula) 
  (setq ulaula (vl-string-subst "|" "\\" blabla))
  (while (/= blabla ulaula)
    (setq blabla (vl-string-subst "|" "\\" ulaula))
    (setq ulaula (vl-string-subst "|" "\\" blabla))
  )
  ulaula
); defun 종료

(vl-load-com)
(defun c:Example_ReadOnly()
    ;; This example shows if current drawing file is read only or not
    (setq acadObj (vlax-get-acad-object))
    (setq doc (vla-get-ActiveDocument acadObj))
    
    (if (= (vla-get-ReadOnly doc) :vlax-true)
        (alert "The current drawing file is read only.")
        (alert "The current drawing file is read-write.")
    )
)

;-----------------------------------------------------
; FOS 명령어설정
;-----------------------------------------------------
(defun c:FOS (/ myear mmonth mday mtime mdstr i
               loginn mycad file fn batang docs doclen OFlst)
  
  (setq mday (getvar 'CDATE))
  (setq myear (fix (/ mday 10000)))
  (setq mday (- mday (* myear 10000)))
  (setq mmonth (fix (/ mday 100)))
  (setq mday (- mday (* mmonth 100)))
  (setq mtime (itoa (fix (* (- mday (fix mday)) 10000))))
  (setq mday (fix mday))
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
  (princ (strcat "\n오늘은 " myear "년 " mmonth "월 " mday "일, 현재시각 " mtime "i"))
  (princ (strcat "\n두구두구! FOP 빠른파일열기(" mdstr " " mtime "i).lsp의 작성을 시작합니다."))
  (setq loginn (getvar 'loginname))
  (setq mycad (getvar 'program))
  (cond
    ((= mycad "acad") (setq mcadn "오토캐드"))
    ((= mycad "BRICSCAD") (setq mcadn "브릭스캐드"))
    ((= mycad "ZWCAD") (setq mcadn "ZW캐드"))
    ((= mycad "gcad") (setq mcadn "지스타캐드"))
    ((= mycad "icad") (setq mcadn "캐디안"))
    (T (setq mcadn "캐드프로그램"))
  )
  ;(setq batang "저장할 위치(\를 \\으로 쓸것)")로 바꾸면 해당위치에 파일생성가능
  (setq batang (strcat (getenv "USERPROFILE") "\\Desktop"))
  
  (vl-load-com)
  (setq docs (vla-get-Documents (vlax-get-acad-object)))
  (setq doclen (vla-get-Count docs))
  (setq OFlst nil)
  ;; 각 도면에 대해 반복
  (setq i 0)
  (repeat doclen
    (setq docitem (vla-item docs i))
    (setq docname (vla-get-FullName docitem))
    (setq docname (BackslashDatch docname))
    (if (= (vla-get-ReadOnly docitem) :vlax-true)
        (setq OFlst (cons (list docname T) OFlst))
        (setq OFlst (cons (list docname nil) OFlst))
    )
    (setq i (1+ i))
  )
  (setq OFlst (reverse OFlst)) 
  
  (vl-load-com)
  (setq file (strcat batang "\\FOP 빠른파일열기.lsp"))
  (setq fn (open file "w"))
  (write-line ";=====================================================" fn)
  (write-line "; FOP 빠른파일열기" fn)
  (write-line "; 만들수있도록만든이 김호영 (@hogiyo95)\n" fn)
  (write-line (strcat "; Fast OPen (" mdstr " " mtime "i)") fn)
  (write-line (strcat "; (" loginn ") " mcadn "에서 추출한 파일이며,") fn)
  (write-line "; \"FOS\"명령을 실행할 당시 열려있던 파일들을 모두 엽니다." fn)
  (write-line "; 먼저 캐드를 실행 후, 이 파일을 로드해주시면 됩니다." fn)
  (write-line (strcat "; 명령어 \"FOP\"를 입력하여 작동시킵니다.\n") fn)
  (write-line "; 읽기전용으로 열고있던 파일은 읽기전용으로 엽니다." fn)
  (write-line (strcat "; 생성: " mdstr) fn)         
  (write-line ";=====================================================" fn)
  (write-line "; 함수 BackslashRestore" fn)
  (write-line "(defun BackslashRestore (blabla / ulaula)" fn)
  (write-line "  (setq ulaula (vl-string-subst \"\\\\\" \"|\" blabla))" fn)
  (write-line "  (while (/= blabla ulaula)" fn)
  (write-line "    (setq blabla (vl-string-subst \"\\\\\" \"|\" ulaula))" fn)
  (write-line "    (setq ulaula (vl-string-subst \"\\\\\" \"|\" blabla))" fn)  
  (write-line "  )" fn)
  (write-line "  ulaula" fn)
  (write-line ");defun 종료\n" fn)
  (write-line ";-----------------------------------------------------" fn)
  (write-line "; FOP 명령어설정" fn)
  (write-line ";-----------------------------------------------------" fn)
  (write-line "(defun c:FOP ()" fn)
  (foreach yoso OFlst
    (if (cadr yoso)
      (write-line (strcat "  (vla-open (vla-get-documents (vlax-get-acad-object)) (BackslashRestore \"" (car yoso) "\") :vlax-true)") fn)
      (write-line (strcat "  (vla-open (vla-get-documents (vlax-get-acad-object)) (BackslashRestore \"" (car yoso) "\") :vlax-false)") fn)
    )
  )
  (write-line "  (princ \"\\n자! 모든 파일이 열렸습니다\")" fn)
  (write-line "  (princ)" fn)
  (write-line ");defun 종료" fn)
  (close fn)
  (startapp "explorer" batang)
  (princ "\n바탕화면에서 \"FOP 빠른파일열기.lsp\"를 찾아보세요")
  (princ)
)