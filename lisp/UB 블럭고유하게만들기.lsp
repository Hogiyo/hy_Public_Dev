;=====================================================
;  UB 블럭고유하게만들기
;  만든이 김호영 (@hogiyo95)

;  Unique Block
;  스케치업의 Make Unique를 생각하시면 됩니다.
;  선택한 블록의 이름을 변경하고, 같은 블록은
;  같은 이름으로 변경되게 하였습니다.
;  명령어 'UBB'를 통해 블럭안의 블럭까지
;  고유하게 만드는 기능도 구현하였습니다.

;  제작: 2024.12.12
;=====================================================
;-----------------------------------------------------
; 함수설정
;-----------------------------------------------------
;   함수01. LM:getitem
(defun LM:getitem ( col idx / obj )
    (if (not (vl-catch-all-error-p (setq obj (vl-catch-all-apply 'vla-item (list col idx)))))
        obj
    )
);함수01 defun 종료
;-----------------------------------------------------
;   함수02. hy_CopyBlockDefinition
(defun hy_CopyBlockDefinition (name newname doc dbx dynamicp / abc dbc def rtn)
  (setq abc (vla-get-blocks doc))
  (setq dbc (vla-get-blocks dbx))
  (if dynamicp
    (if (and abc 
             dbc
             (setq def (LM:getitem abc name))
             (not (LM:getitem abc newname))
        )
      (progn
        (vlax-invoke doc 'copyobjects (list def) dbc)
        (vla-put-name (vla-item dbc (1- (vla-get-count dbc))) newname)
        (vlax-invoke dbx 'copyobjects (list (vla-item dbc newname)) abc)
        (setq rtn (LM:getitem abc newname))
      )
    )
    (if (and abc 
             dbc 
             (setq def (LM:getitem abc name)) 
             (not (LM:getitem abc newname))
        )
      (progn
        (vlax-invoke doc 'copyobjects (list def) dbc)
        (vla-put-name (setq def (LM:getitem dbc name)) newname)
        (vlax-invoke dbx 'copyobjects (list def) abc)
        (setq rtn (LM:getitem abc newname))
      )
    )
  )
  rtn
);함수02 defun 종료
;-----------------------------------------------------
;   함수03. GetXrefNameinDoc
(defun GetXrefNameinDoc (doc / theblocks theList yesxref ablock)
  (setq theblocks (vla-get-blocks doc))
  (setq theList '())
  (vlax-for item theblocks
    (setq yesxref (vlax-get-property item 'isXref))
    (if (= yesxref :vlax-true)
      (progn
        (setq ablock (vlax-get-property item 'Name))
        (setq theList (append (list ablock) theList))
      );progn
    );if
  );vlax-for
  theList
);함수03 defun 종료
;-----------------------------------------------------
;   함수04. GetNestBlkNamelst
(defun GetNestBlkNamelst (blkname doc xreflst / blk i entdat name namelst innerlst innerdat)
  (setq namelst nil)
  (setq blk (vla-item (vla-get-blocks doc) blkname))
  (vlax-for obj blk
    (setq entdat (entget (vlax-vla-object->ename obj)))
    (if (= "INSERT" (cdr (assoc 0 entdat)))
      (progn
        (setq name (cdr (assoc 2 entdat)))
        (if (not (or (member name (mapcar 'car namelst))
                     (member name xreflst)
                 )
            )
          (if (wcmatch name "*[*]*")
            (progn
              (setq effname (vlax-get-property obj (if (vlax-property-available-p obj 'effectivename) 'effectivename 'name)))
              (setq innerlst (GetNestBlkNamelst effname doc xreflst))
              (if innerlst
                (progn
                  (setq i 0)
                  (repeat (length innerlst)
                    (setq innerdat (nth i innerlst))
                    (if (not (member (car innerdat) (mapcar 'car namelst)))
                      (setq namelst (cons innerdat namelst))
                    )
                    (setq i (1+ i))
                  )
                  (setq namelst (cons (list effname T T) namelst))
                )
                (setq namelst (cons (list effname T nil) namelst))
              )
            )
            (progn
              (setq innerlst (GetNestBlkNamelst name doc xreflst))
              (if innerlst
                (progn
                  (setq i 0)
                  (repeat (length innerlst)
                    (setq innerdat (nth i innerlst))
                    (if (not (member (car innerdat) (mapcar 'car namelst)))
                      (setq namelst (cons innerdat namelst))
                    )
                    (setq i (1+ i))
                  )
                  (setq namelst (cons (list name nil T) namelst))
                )
                (setq namelst (cons (list name nil nil) namelst))
              )
            )
          )
        )
      )
    )
  )
  namelst
);함수04 defun 종료

;-----------------------------------------------------
; UB 메인명령어설정
;-----------------------------------------------------
(defun c:UB (/ press UBBss cmd *error* hy_GetNameUnique i j ent kind xreflst 
              count namelst1 namelst2 entdat name newname pos vlaent 
              app doc dbx vrs effname prp)
  (setq cmd (getvar "CMDECHO"))
  (setq press (ssget "I"))
  (setq dbx nil)
  (setvar "CMDECHO" 0)
  (command "UNDO" "BE")
  
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*") 
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (if (not count) (setq count 0))
    (if dbx (vlax-release-object dbx))
    (princ (strcat "\n블록 " (itoa count) "개 이름 변경완료! 총 " (itoa (length namelst1)) "종"))
    (princ)
  ); 에러대응 함수설정
  
	(defun hy_GetNameUnique (str / ret)
	  (while 
     (tblsearch "BLOCK" (setq ret (strcat str "-" (vl-filename-base (vl-filename-mktemp "")))))
    )
	  ret
	)
  
  (vl-load-com)
  (if press
    (progn
      (setq UBss (ssadd))
      (setq i 0)
      (repeat (sslength press)
        (setq ent (ssname press i))
        (setq kind (cdr (assoc 0 (entget ent))))
        (if (= kind "INSERT")
          (ssadd ent UBss)
        )
        (setq i (1+ i))
      )
    )
    (setq UBss (ssget (list (cons 0 "INSERT"))))
  )
  (setq app (vlax-get-acad-object))
  (setq doc (vla-get-activedocument app))
  (setq dbx
      (vl-catch-all-apply 'vla-getinterfaceobject
          (list app
              (if (< (setq vrs (atoi (getvar 'acadver))) 16)
                  "objectdbx.axdbdocument"
                  (strcat "objectdbx.axdbdocument." (itoa vrs))
              )
          )
      )
  )
  (setq xreflst (GetXrefNameinDoc doc))
  (setq namelst1 nil)
  (setq namelst2 nil)
  (setq i 0)
  (setq count 0)
  (repeat (sslength UBss)
    (setq ent (ssname UBss i))
    (setq entdat (entget ent))
    (setq name (cdr (assoc 2 entdat)))
    (if (not (member name xreflst))
      (if (wcmatch name "*[*]*")
        (progn
          (setq vlaent (vlax-ename->vla-object ent))
          (setq effname (vlax-get-property vlaent (if (vlax-property-available-p vlaent 'effectivename) 'effectivename 'name)))
          (if (member effname namelst1)
            (progn
              (setq pos (vl-position effname namelst1))
              (setq newname (nth pos namelst2))
            )
            (progn
              (setq newname (hy_GetNameUnique effname))
              (setq namelst1 (cons effname namelst1))
              (setq namelst2 (cons newname namelst2))
              (hy_CopyBlockDefinition effname newname doc dbx T)
            )
          )
          (setq prp (mapcar 'vla-get-value (vlax-invoke vlaent 'getdynamicblockproperties)))
          (vla-put-name vlaent newname)
          (mapcar
             '(lambda ( a b )
                  (if (/= "ORIGIN" (strcase (vla-get-propertyname a)))
                      (vla-put-value a b)
                  )
              )
              (vlax-invoke vlaent 'getdynamicblockproperties) prp
          )
          (setq count (1+ count))
        )
        (progn
          (if (member name namelst1)
            (progn
              (setq pos (vl-position name namelst1))
              (setq newname (nth pos namelst2))
            )
            (progn
              (setq newname (hy_GetNameUnique name))
              (setq namelst1 (cons name namelst1))
              (setq namelst2 (cons newname namelst2))
              (hy_CopyBlockDefinition name newname doc dbx nil)
            )
          )
          (setq entdat (subst (cons 2 newname) (cons 2 name) entdat))
          (entmod entdat)
          (setq count (1+ count))
        )
      )
    )
    (setq i (1+ i))
  )
  (vlax-release-object dbx)
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ (strcat "\n블록 " (itoa count) "개 이름 변경완료! 총 " (itoa (length namelst1)) "종"))
  (princ)
)

;-----------------------------------------------------
; UBB 메인명령어설정
;-----------------------------------------------------
(defun c:UBB (/ press UBss cmd *error* hy_GetNameUnique i ent kind xreflst namelst1 namelst2
              blkopenplst entdat name newname pos vlaent app doc dbx vrs effname prp
              count nestblknamelst nestdat nestname newnestname blkname balert blkss blkchangep)
  
  (setq cmd (getvar "CMDECHO"))
  (setq press (ssget "I"))
  (setq dbx nil)
  (setvar "CMDECHO" 0)
  (command "UNDO" "BE")
  
  (defun *error*(msg)
    (or (wcmatch (strcase msg) "*BREAK,*CANCEL*,*EXIT*") 
      (princ (strcat "\n**에-러: " msg " **"))
    )
    (if dbx (vlax-release-object dbx))
    (if (not count) (setq count 0))
    (command-s "UNDO" "E")
    (setvar "CMDECHO" cmd)
    (princ (strcat "\n블록 " (itoa count) "개 이름 변경완료! 총 " (itoa (length namelst1)) "종"))
    (princ)
  ); 에러대응 함수설정
  
	(defun hy_GetNameUnique (str / ret)
	  (while 
     (tblsearch "BLOCK" (setq ret (strcat str "-" (vl-filename-base (vl-filename-mktemp "")))))
    )
	  ret
	)
  
  (vl-load-com)
  (if press
    (progn
      (setq UBBss (ssadd))
      (setq i 0)
      (repeat (sslength press)
        (setq ent (ssname press i))
        (setq kind (cdr (assoc 0 (entget ent))))
        (if (= kind "INSERT")
          (ssadd ent UBBss)
        )
        (setq i (1+ i))
      )
    )
    (setq UBBss (ssget (list (cons 0 "INSERT"))))
  )
  (setq app (vlax-get-acad-object))
  (setq doc (vla-get-activedocument app))
  (setq dbx
      (vl-catch-all-apply 'vla-getinterfaceobject
          (list app
              (if (< (setq vrs (atoi (getvar 'acadver))) 16)
                  "objectdbx.axdbdocument"
                  (strcat "objectdbx.axdbdocument." (itoa vrs))
              )
          )
      )
  )
  (setq xreflst (GetXrefNameinDoc doc))
  
  (setq namelst1 nil)
  (setq namelst2 nil)
  (setq blkopenplst nil)
  (setq i 0)
  (repeat (sslength UBBss)
    (setq ent (ssname UBBss i))
    (setq entdat (entget ent))
    (setq name (cdr (assoc 2 entdat)))
    (if (not (member name xreflst))
      (if (wcmatch name "*[*]*")
        (progn
          (setq vlaent (vlax-ename->vla-object ent))
          (setq effname (vlax-get-property vlaent (if (vlax-property-available-p vlaent 'effectivename) 'effectivename 'name)))
          (if (not (member effname namelst1))
            (progn
              (setq newname (hy_GetNameUnique effname))
              (setq namelst1 (cons effname namelst1))
              (setq namelst2 (cons newname namelst2))
              (hy_CopyBlockDefinition effname newname doc dbx T)
              (setq nestblknamelst (GetNestBlkNamelst effname doc xreflst))
              (if nestblknamelst
                (progn
                  (setq blkopenplst (cons T blkopenplst))
                  (setq j 0)
                  (repeat (length nestblknamelst)
                    (setq nestdat (nth j nestblknamelst))
                    (setq nestname (car nestdat))
                    (if (not (member nestname namelst1))
                      (progn
                        (setq newnestname (hy_GetNameUnique nestname))
                        (setq namelst1 (cons nestname namelst1))
                        (setq namelst2 (cons newnestname namelst2))
                        (hy_CopyBlockDefinition nestname newnestname doc dbx (cadr nestdat))
                        (setq blkopenplst (cons (caddr nestdat) blkopenplst))
                      )
                    )
                    (setq j (1+ j))
                  )
                )
                (setq blkopenplst (cons nil blkopenplst))
              )

            )
          )
        )
        (if (not (member name namelst1))
          (progn
            (setq newname (hy_GetNameUnique name))
            (setq namelst1 (cons name namelst1))
            (setq namelst2 (cons newname namelst2))
            (hy_CopyBlockDefinition name newname doc dbx nil)
            (setq nestblknamelst (GetNestBlkNamelst name doc xreflst))
            (if nestblknamelst
              (progn
                (setq blkopenplst (cons T blkopenplst))
                (setq j 0)
                (repeat (length nestblknamelst)
                  (setq nestdat (nth j nestblknamelst))
                  (setq nestname (car nestdat))
                  (if (not (member nestname namelst1))
                    (progn
                      (setq newnestname (hy_GetNameUnique nestname))
                      (setq namelst1 (cons nestname namelst1))
                      (setq namelst2 (cons newnestname namelst2))
                      (hy_CopyBlockDefinition nestname newnestname doc dbx (cadr nestdat))
                      (setq blkopenplst (cons (caddr nestdat) blkopenplst))
                    )
                  )
                  (setq j (1+ j))
                )
              )
              (setq blkopenplst (cons nil blkopenplst))
            ); if nestblknamelst
          )
        )
      )
    )
    (setq i (1+ i))
  )
  (vlax-release-object dbx)
  (setq dbx nil)
  
  (setq count 0)
  (setq i 0)
  (repeat (sslength UBBss)
    (setq ent (ssname UBBss i))
    (setq entdat (entget ent))
    (setq name (cdr (assoc 2 entdat)))
    (if (not (member name xreflst))
      (if (wcmatch name "*[*]*")
        (progn
          (setq vlaent (vlax-ename->vla-object ent))
          (setq effname (vlax-get-property vlaent (if (vlax-property-available-p vlaent 'effectivename) 'effectivename 'name)))
          (setq pos (vl-position effname namelst1))
          (if pos 
            (progn
              (setq newname (nth pos namelst2))
              (setq prp (mapcar 'vla-get-value (vlax-invoke vlaent 'getdynamicblockproperties)))
              (vla-put-name vlaent newname)
              (mapcar
                 '(lambda ( a b )
                      (if (/= "ORIGIN" (strcase (vla-get-propertyname a)))
                          (vla-put-value a b)
                      )
                  )
                  (vlax-invoke vlaent 'getdynamicblockproperties) prp
              )
              (setq count (1+ count))
            )
          )
        )
        (progn
          (setq pos (vl-position name namelst1))
          (if pos
            (progn
              (setq newname (nth pos namelst2))
              (setq entdat (subst (cons 2 newname) (cons 2 name) entdat))
              (entmod entdat)
              (setq count (1+ count))
            )
          )
        )
      )
    )
    (setq i (1+ i))
  )
  (cond 
    ((/= "" (getvar "REFEDITNAME")) 
     (progn
       (initcommandversion 1)
       (command "_.REFCLOSE" "_sav")
    ))
    ((/= 0 (getvar "BLOCKEDITOR")) 
     (progn
       (initcommandversion 1)
       (command "_.BCLOSE" "_sav")
    ))
  )
  (setq i 0)
  (repeat (length namelst2)
    (setq blkname (nth i namelst2))
    (if (nth i blkopenplst)
      (progn
        (setq balert (vl-catch-all-apply '(lambda (x) (command "-BEDIT" x)) (list blkname)))
        (if (not (vl-catch-all-error-p balert))
          (progn
            (setq blkchangep nil)
            (setq blkss (ssget "X" (list (cons 0 "INSERT"))))
            (if blkss
              (progn
                (setq j 0)
                (repeat (sslength blkss)
                  (setq ent (ssname blkss j))
                  (setq entdat (entget ent))
                  (setq name (cdr (assoc 2 entdat)))
                  (if (not (member name xreflst))
                    (if (wcmatch name "*[*]*")
                      (progn
                        (setq vlaent (vlax-ename->vla-object ent))
                        (setq effname (vlax-get-property vlaent (if (vlax-property-available-p vlaent 'effectivename) 'effectivename 'name)))
                        (setq pos (vl-position effname namelst1))
                        (if pos 
                          (progn
                            (setq newname (nth pos namelst2))
                            (setq prp (mapcar 'vla-get-value (vlax-invoke vlaent 'getdynamicblockproperties)))
                            (vla-put-name vlaent newname)
                            (mapcar
                               '(lambda ( a b )
                                    (if (/= "ORIGIN" (strcase (vla-get-propertyname a)))
                                        (vla-put-value a b)
                                    )
                                )
                                (vlax-invoke vlaent 'getdynamicblockproperties) prp
                            )
                            (setq count (1+ count))
                            (if (not blkchangep) (setq blkchangep T))
                          )
                        )
                      )
                      (progn
                        (setq pos (vl-position name namelst1))
                        (if pos
                          (progn
                            (setq newname (nth pos namelst2))
                            (setq entdat (subst (cons 2 newname) (cons 2 name) entdat))
                            (entmod entdat)
                            (setq count (1+ count))
                            (if (not blkchangep) (setq blkchangep T))
                          )
                        )
                      )
                    )
                  )
                  (setq j (1+ j))
                )
                (if blkchangep
                  (progn
                    (initcommandversion 1)
                    (command "_.BCLOSE" "_sav")
                  )
                  (command "_.BCLOSE")
                )
              )
              (command "_.BCLOSE")
            )
          )
        )
      )
    )
    (setq i (1+ i))
  )
  
  (command "UNDO" "E")
  (setvar "CMDECHO" cmd)
  (princ (strcat "\n블록 " (itoa count) "개 이름 변경완료! 총 " (itoa (length namelst1)) "종"))
  (princ)
)