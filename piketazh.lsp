(vl-load-com)
(defun DrawLeader (pt txt txt_pkt / p1 p2 p3)
  (setq	p1 (polar pt (/ pi 4.0) 10.0)
	p2 (polar p1 0 15.0)
	p3 (polar p1 0 7.5)
  )
  (entmake
    (list
      '(0 . "LEADER")
      '(8 . "Пикеты")
      '(100 . "AcDbEntity")
      '(100 . "AcDbLeader")
      (cons 10 pt)
      (cons 10 p1)
      (cons 10 p2)
      (list -3
	    (list
	      "ACAD"
	      '(1000 . "DSTYLE")
	      '(1002 . "{")
	      '(1070 . 41)
	      (cons 1040 5)
	      '(1002 . "}")
	    )
      )
    )
  )
  (entmakeX
    (list '(0 . "MTEXT")
	  '(100 . "AcDbEntity")
	  '(100 . "AcDbMText")
	  (cons 1 (strcat txt "\n" txt_pkt))
	  '(8 . "Пикеты")
	  (cons 10 p3)
	  (cons 40 2.5)
	  (cons 71 5)
    )
  )
)
(defun DrawPk (pt ang txt)
  (entmake (list '(0 . "LINE")
		 (cons 8 "Пикеты")
		 (cons 10 (polar pt (- ang (* 0.5 pi)) 1.0))
		 (cons 11 (polar pt (+ ang (* 0.5 pi)) 1.0))
	   )
  )
  (setq ang (rem ang (* 2.0 pi)))
  (setq	ang
	 (if
	   (or (and (>= (abs ang) 0.0) (<= (abs ang) (* 0.5 pi)))
	       (and (>= (abs ang) (* 1.5 pi)) (< (abs ang) (* 2.0 pi)))
	   )
	    ang
	    (+ ang pi)
	 )
  )
  (entmake (list '(0 . "TEXT")
		 (cons 1 txt)
		 (cons 8 "Пикеты")
		 (cons 10 pt)
		 (cons 11 pt)
		 (cons 40 2.5)
		 (cons 41 0.75)
		 (cons 50 ang)
		 (cons 72 1)
		 (cons 73 1)
	   )
  )
)
(defun c:me:pk (/  obj	   beg_pt  beg_pk  end_pk  beg_plus
		   lpt	   flag	   i	   vla_obj pkt	   Polylen
		   pt	   ang	   deriv
		  )
  (setq flag nil)
  (while (not flag)
    (setq obj (entsel "\nВыберите полилинию, указав начало трассы:"))
    (if	(= (cdr (assoc 0 (entget (car obj)))) "LWPOLYLINE")
      (setq flag t)
    )
  )
  (setq beg_pt (trans (cadr obj) 1 0))
  (setq beg_pk (getint "\nНачальный пикет:"))
  (setq beg_plus (getreal "\nПлюс:"))
  (setq	lpt (mapcar 'cdr
		    (vl-remove-if-not
		      '(lambda (x) (= (car x) 10))
		      (entget (car obj))
		    )
	    )
  )
;;; Если расстояния от точки, которой выделили полилинию больше чем от начала этой полилинии, то реверс объекта
  (if (< (distance beg_pt (last lpt)) (distance beg_pt (car lpt)))
    (setq beg_pt (last lpt)
	  flag	 t
    )
    (setq beg_pt (car lpt)
	  flag	 nil
    )
  )
  (setq	i	1
	vla_obj	(vlax-ename->vla-object (car obj))
  )
  (foreach a lpt
    (setq pkt (+ (* 100.0 beg_pk)
		 beg_plus
		 (abs
		   (-
		     (vlax-curve-getdistatpoint
		       vla_obj
		       (vlax-curve-getclosestpointto vla_obj a)
		     )
		     (vlax-curve-getdistatpoint
		       vla_obj
		       (vlax-curve-getclosestpointto vla_obj beg_pt)
		     )
		   )
		 )
	      )
    )
    (DrawLeader
      a
      (strcat "Уг." (itoa i))
      (strcat "ПК"
	      (itoa (fix (/ pkt 100.0)))
	      "+"
	      (rtos (- pkt (* 100.0 (fix (/ pkt 100.0)))) 2 2)
      )
    )
    (setq i (1+ i))
  )
  (setq	Polylen	(vlax-curve-getdistatparam
		  vla_obj
		  (vlax-curve-getendparam vla_obj)
		)
	end_pk	(fix (/ (+ (* 100.0 beg_pk) beg_plus Polylen) 100.0))
	lpt	nil
	i	(1+ beg_pk)
  )
  (while (<= i end_pk)
    (setq pt	(vlax-curve-getpointatdist
		  vla_obj
		  (if (not flag)
		    (- (* i 100.0) (* beg_pk 100.0) beg_plus)
		    (- PolyLen (- (* i 100.0) (* beg_pk 100.0) beg_plus))
		  )
		)
	  deriv	(vlax-curve-getFirstDeriv
		  vla_obj
		  (vlax-curve-getParamAtPoint vla_obj pt)
		)
	  ang	(atan (cadr deriv) (car deriv))
    )
    (DrawPk pt ang (strcat "ПК" (itoa i)))
    (setq i (1+ i))
  )
)
