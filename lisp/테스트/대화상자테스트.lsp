(defun c:dtest (/ dcl_id)
  (setq dcl_id (load_dialog "C:\\PVI_lisp\\PCU_Dialog.dcl"))
  (if (new_dialog "PCU_Setting" dcl_id)
    (progn
      (action_tile "accept" "(done_dialog)")
      (start_dialog)
      (unload_dialog dcl_id)
    )
    nil
  )
)

(defun c:dtest2 (/ dcl_id)
  (setq dcl_id (load_dialog "C:\\영신방재 리습구동폴더\\DPD_가지배관작성옵션지정.dcl"))
  (if (new_dialog "DPD_Setting" dcl_id)
    (progn
      (action_tile "accept" "(done_dialog)")
      (start_dialog)
      (unload_dialog dcl_id)
    )
    nil
  )
)