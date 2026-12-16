;;
;; primdisp.l
;; $Revision: 1.1.1.1 $
;;

(defun clear-win! (win)
  (clear-area win :x 0 :y 0 :width (width-win win) :height (height-win win)))

(defun draw-nikuduked-skelton (win prim mincho-gothic)
  (setq prim (shapeup-skelton prim))
  (if (null (car prim))
      (beep win)
    (let ((outline (skelton2list (applykanji prim) mincho-gothic))
	  (save (get-winprop win 'button-press-handler))
	  (loopend nil))
      (clear-win! win)
      (mapcar outline 
	      (function (lambda (x) (fill-polygon-win! win (setpart1 x)))))
      (display-force-output (window-display win)))))

(defun show-nikuduked-skelton (win prim mincho-gothic)
  (setq prim (shapeup-skelton prim))
  (if (null (car prim))
      (beep win)
    (let ((outline (skelton2list (applykanji prim) mincho-gothic))
	  (save (get-winprop win 'button-press-handler))
	  (loopend nil))
      (clear-win! win)
      (mapcar outline 
	      (function (lambda (x) (show-polygon-win! win (setpart1 x)))))
      (display-force-output (window-display win)))))

(defun draw-nikuduked-skelton-win! (win prim mincho-gothic)
  (setq prim (shapeup-skelton prim))
  (if (null (car prim))
      (beep win)
    (let ((outline (skelton2list (applykanji prim) mincho-gothic))
	  (save (get-winprop win 'button-press-handler))
	  (loopend nil))
      (mapcar outline 
	      (function (lambda (x) (fill-polygon-win! win (setpart1 x)))))
      (display-force-output (window-display win)))))
  
