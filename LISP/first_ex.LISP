;;factorial(n)=1, if n<=1
;;             n*factorial(n-1),otherwise
(defun factorial (n)
(cond
 ( (<= n 1) 1)
 (t (* n (factorial(- n 1 ))))
)
)

;;suma(l1...ln)=0, if n=0
;;              l1+suma(l2..ln),otherwise

(defun suma(L)
(cond
 ( (null L ) 0)
 (t (+ (car L) (suma (cdr L))))
)
)


;;merge two sorted lists without keeping the doubles
;;merge(l1...ln,k1..km)=k1...km, if n=0
;;                      l1...ln, if m=0
;;                      l1 U merge(l2...ln,k1..km), if l1<k1
;;                      k1 U merge(l1...ln,k2..km), if l1>k1
;;                      l1U merge(l2..ln,k2..km) , if l1=k1


(defun mymerge( L K)
(cond 
 ( (null K) L)
 ( (null L) K)
 ( (< (car L) (car K) ) (cons (car L) (mymerge (cdr L) K)))
 ( (< (car K) (car L) ) (cons (car K) (mymerge L (cdr K))))
 (t (cons (car L) (mymerge (cdr L) (cdr K))))
)
)

;;remove all occ of an element in a nonliner list
;;remOcc(e,l1...ln)=[],if n=0
;;                  remOcc(e,l2...ln),if l1=e
;;                  remOcc(e,l1) U remOcc(e,l2...ln), if l1 list
;;                  l1 U remOcc(l2...ln), otherwise
(defun remOcc(e L)
(cond
 ( (null L) nil)
 ( (listp (car L)) (cons (remOcc e (car L)) (remOcc e (cdr L))))
 ( (= (car L) e) (remOcc e (cdr L)))
 (t (cons (car L) (remOcc e (cdr L))))

)
)


;;build a list with the positions of the min number from a linear list
;;1. numerical list
;;
(defun min_el ( a b)
(cond
 ( (< a b) a)
 (t b)
)
)
;;min_list(l1...ln)=1000,if n=0
;;                  min_el(l1, min_list(l2...ln)),otherwise
(defun min_list(L)
(cond
 ( (null L) 1000)
 ( t (min_el (car L) (min_list (cdr L))))

)
)


;;pos_min(l1...ln,el_min,pos)=[],if n=0
;;                            pos U pos_min(l2...ln,el_min,pos+1), if l1=el_min
;;                            pos_min(l2...ln,el_min,pos+1), otherwise

;;pos_main(l1...ln)=pos_min(l1...ln,min_list(l1...ln),0)
(defun pos_min(L e pos)
(cond
 ((null L) nil)
 ( (= (car L) e) (cons pos (pos_min (cdr L) e (+ pos 1))))
 (t (pos_min ( cdr L) e (+ pos 1)))


)
)

(defun pos_main(L)
  (pos_min L (min_list L) 0)
)

;;2. non-numerical list
(defun min_el2 (a b)
(cond 
 ( (null a) b)
 ( (null b) a)
 ( (< a b) a)
 (t b)

)
)

(defun min_list2 (L)
(cond
 ( (null L) nil)
 ( (numberp (car L) ) (min_el2 (car L) (min_list2 (cdr L))))
 (t (min_list2( cdr L)))

)
)

(defun pos_min2(L e pos)
(cond
 ((null L) nil)
 ((numberp (car L))
  (cond
   ((equal (car L) e) (cons pos (pos_min2 (cdr L) e (+ pos 1))))
   (t (pos_min2 (cdr L) e (+ pos 1)))
   ))
 (t (pos_min2 (cdr L) e (+ pos 1)))

)
)

(defun pos_main2 (L)
  (pos_min2 L (min_list2 L) 0)
)

;;add elements from N to N
;;addN(l1...ln,e,pos,N)=[],if n=0
;;                      e U addN(l1...ln,e,pos+1,N),if pos mod N=0
;;                      l1 U addN(l2..ln,e,pos+1,N),otherwise
(defun addN (L e pos N)
(cond
 ((null L) nil)
 ( (equal 0 (mod pos N)) (cons e (addN  L e (+ pos 1) N)))
 (t (cons (car L) (addN (cdr L) e (+ pos 1) N)))
)
)

(defun addNMain(L e N)
  (addN L e 1 N)
)


;;sum of elements with and without colector
;;sum(l1...ln)=0, if n=0
;;             l1+sum(l2...ln),otherwise
(defun sum_el(L)
(cond
 ( (null L) 0)
 (t (+ (car L) (sum_el (cdr L))))

)
)

;;sumC(l1...ln,c)=c, if n=0
;;                sumC(l2...ln,c+l1),otherwise


;;sumCMain(l1...ln)=sumC(l1...ln,0)
(defun sumC(L c)
(cond
 ((null L) c)
 (t (sumC (cdr L) (+ c (car L))))
)
)

(defun sumCMain(L)
  (sumC L 0)
)
