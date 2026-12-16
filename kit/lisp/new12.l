(setq new12 '(
¥©
¥Á
¥Â
¥Î
¥ò
°®
°ì¤à¤Î¤¸
°¯
°°
°»
Âæ
°¼
°À
°Æ
½÷
°Õ
¿´
°×
°ç
°ç¤Î²¼
°è
¤Û¤³
°é
°ê
Í­
°î
»®
°ï
¤·¤ó¤Ë¤å¤¦
°ð
°ô
°÷
°ø
°ú
µÝ
°þ
±¾
±¢
±£
±¦
±§
¤¦¤«¤ó¤à¤ê
±ª
±®
±°
¤¤¤·¤Ø¤ó
±²
Ó¥
±³
¤¯¤Á¤Ø¤ó
±´
±µ
±µ¤Î²¼
±¶
°Ó
±¸
Ï·
±¹
±¼
±½
±¾
±¿
±À
±Á
¤Ë¤ó¤Ù¤ó
±Ã
±Ã¤Îº¸
±Ä
Ï¤
±È
±Í
±û
±Ï
±×
±Ø
¼Ü
±Û
±Ü
±â
±ã
±ä
±å
±ç
°ìÍ§
±è
È¬¸ý
±ê
±í
±ò
±ô
È¬¸ý
±õ
Í¼¤Õ¤·¤Å¤¯¤ê
±ö
±ö¤Î±¦
±÷
¤Ò¤È¤«¤·¤é¤Æ¤ó¤Æ¤ó
±ú
±ü
²¢
²£
²«
²¤
¶è
²¥
²©
²ª
²«
²¬
²®
²¯
²°
²±
²²
²³
¤¿¤ÆÍÑ
²´
¤¦¤·¤Ø¤ó
²µ
²¶
²¸
²¹
²º
²»
Æü
²¼
²½
²¾
È¿
²¿
²À
²Ã
²Á
²Ã
²Ä
²Å
²È
²É
²Ê
²Î
²Ï
²Ð
²Ñ
²Õ
¸Ç
²Ö
²×
²Ø
²Ù
²Û
²ß
²à
²å
²æ
²è
²ê
²ç¤â¤É¤­
²ë
²ì
²í
²ç¤â¤É¤­
²î
²ï
²ð
²ñ
²ò
²ó
²ô
²ö
²÷
²ø
³¥
³¦
³©
³ª
³±
³²
³³
·½
³¶
³·
³¸
³¹
³»
ì±
³À
ÏË
³Á
»Ô
³Ã
¸û
³Ä
³Å
³È
¹­
³É
³Î
³×
³Û
³Ü
³Ý
³ß
ÅÚ
³á
¤·¤«¤Ð¤Í¤«¤ó¤à¤ê
³ã
³ã¤Î±¦
³å
Æ÷
³é
³ë
³ì
³í
³ï
³ð
³ñ
²Ö
³ù
·ó
³ú
³û
Ä»
³ü
É´
³ý
³þ
Àë
))

(mapcar new12 #'(lambda (x) (putprop x 'black 'changed)))
(defun kanjisym (sym)
  (= (logand 128 (sref sym 0)) 128))
(defun checkblack (val)
  (cond ((symbolp val)
	 (cond ((get val 'changed))
	       ((not (and (kanjisym val)(boundp val))) 'white)
	       (t (putprop sym (checkblack (eval val)) 'chnaged))))
	(t
	 (cond ((stringp val) 'whilte)
	       ((not (consp val)) 'white)
	       ((or (stringp (car val))(consp (car val)))'white)
	       (t 
		(do ((l (cdr val)(cdr l)))
		  ((atom l)'white)
		  (and (eq 'black (checkblack (car l)))
		       (exit 'black))))))))

(defun checkgray (from to)
  (do ((j from (1+ j))(ret))
    ((> j to)(nreverse ret))
    (do ((i #x21 (1+ i))(str (make-string 2)(make-string 2))(sym))
      ((> i #x7e))
      (sset str 0 (logor #x80 j))
      (sset str 1 (logor #x80 i))
      (setq sym (intern (symbol str)))
      (and (equal (checkblack sym) 'black)(push sym ret)))))
	    
      
