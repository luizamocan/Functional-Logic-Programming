;;1c
;;c) Write a function to determine the list of all sublists of a given list, on any level.
 ;;A sublist is either the list itself, or any element that is a list, at any level. Example:
 ;;(1 2 (3 (4 5) (6 7)) 8 (9 10)) => 5 sublists :
 ;;( (1 2 (3 (4 5) (6 7)) 8 (9 10)) (3 (4 5) (6 7)) (4 5) (6 7) (9 10) )


(defun sublists_aux (L)
(cond
 ( (null L) nil)
 ( (atom (car L) ) (sublists_aux (cdr L)))
 ( t (my_append (sublists (car L)) (sublists_aux (cdr L))))

)
)

(defun sublists (L)
(cond
 ( (null L) nil)
 ( (atom L) nil)
 (t (cons L (sublists_aux L)))

)
)

;;1d
;;Write a function to transform a linear list into a set.

;;transform(l1...ln)=[],if n=0
;;                   transform(l2...ln),if l1 appears in l2...ln
;;                    l1 U transform(l2...ln),else

(defun appears (L e)
(cond
 ( (null L) nil)
 ( (equal (car L) e) t)
 ( t (appears (cdr L) e))
))

(defun transform (L)
(cond
 ( (null L) nil)
 ( (appears (cdr L) (car L)) (transform (cdr L)))
 ( t (cons (car L) (transform (cdr L))))

)
)

;;2c
;;Write a function to sort a linear list without keeping the double values
(defun insert_element (L e)  ;;return the list after the insertion
(cond
 ( (null L) (list e))
 ( (= e (car L)) L)
 ( (< e (car L))(my_append (my_append (list E) (list (car L))) (cdr L)))
 ( t (cons (car L) (insert_element (cdr L) e)))


)
)

(defun sort_list (L)
(cond
 ( (null L) nil)
 ( t (insert_element  (sort_list (cdr L)) (car L)))

)
)


;;2d
;;) Write a function to return the intersection of two sets.

(defun intersection_sets (L K)
(cond
 ( (null L) nil)
 ( (null K) nil)
 ( (appears k (car L)) (cons (car L) (intersection_sets (cdr L) K)))
 ( t (intersection_sets (cdr L) k))
)
)

;;3c
;;Write a function that returns the greatest common divisor of all numbers in a nonlinear list

(defun cmmdc (a b)
(cond
( (= a 0) b)
( (= b 0) a)
( (< a b) (cmmdc a (- b a)))
( (< b a) (cmmdc (- a b) b))
( t  a)
)
)

(defun cmmdc_nonlin (L c)
(cond

 ( (null L) c)
 ( (atom (car L))
   (cond
     ( (numberp (car L)) (cmmdc_nonlin (cdr L) (cmmdc (car L) c)))
     (t (cmmdc_nonlin (cdr L) c))
   ))
( (listp (car L))
   (cmmdc_nonlin (cdr L) (cmmdc_nonlin (car L) c)))

)
)
(defun main_cmmdc_nonlin (L)
  (cmmdc_nonlin L (car L)))

;;3d
;; Write a function that determines the number of occurrences of a given atom in a nonlinear list.
(defun search_atom (L e c)
(cond
 ( (null L) c)
 ( (atom (car L))
    (cond
      ((equal (car L) e) (search_atom (cdr L) e (+ c 1)))
      (t (search_atom (cdr L) e c))
      ))
 ( t (search_atom (cdr L) e (+ c (search_atom (car L) e 0))))

)
)

;;4c
;; Write a function that, with a list given as parameter, inverts only continuous
 ;;sequences of atoms. Example:
;; (a b c (d (e f) g h i)) ==> (c b a (d (f e) i h g))




;;4d
;; Write a list to return the maximum value of the numerical atoms from a list, at superficial level

(defun max_el (a b)
(cond
 ( (> a b) a)
 ( t b)
))

(defun max_superficial (L c)
(cond
 ( (null L) c)
 ( (atom (car L))
   (cond
     ( (numberp (car L)) (max_superficial (cdr L) (max_el (car L) c)))
     (t (max_superficial (cdr L) c))
     ))
 (t (max_superficial (cdr L) c))
)
)

(defun maxMain (L)
  (max_superficial L 0))

;;5c
;;c) Write a function to determine the number of all sublists of a given list, on any level.
;; A sublist is either the list itself, or any element that is a list, at any level. Example:
;; (1 2 (3 (4 5) (6 7)) 8 (9 10)) => 5 lists:
;;(list itself, (3 ...), (4 5), (6 7), (9 10)).

(defun nr_sublists (L c)
(cond
 ( (null L) c)
 ( (atom (car L)) (nr_sublists (cdr L) c))
 ( t (nr_sublists (cdr L) (+ c (nr_sublists (car L) 1))))
)
)

(defun nr_sublistsMain (L)
	(nr_sublists L 1))
;;5d
;;Write a function to return the number of all numerical atoms in a list at superficial level
(defun numerical_atoms (L c)
(cond
 ( (null L) c)
 ( (atom (car L))
   (cond
    ( (numberp (car L)) (numerical_atoms (cdr L) (+ c 1)))
    (t (numerical_atoms (cdr L) c))
    ))
 (t (numerical_atoms (cdr L) c))
)
)

(defun numerical_atomsMain (L)
  (numerical_atoms L 0))

;;6c
;;c) Write a function to replace each sublist of a list with its last element.
;; A sublist is an element from the first level, which is a list.
;; Example: (a (b c) (d (e (f)))) ==> (a c (e (f))) ==> (a c (f)) ==> (a c f)
;; (a (b c) (d ((e) f))) ==> (a c ((e) f)) ==> (a c f)




;;6d
;;Write a function to merge two sorted lists without keeping double values
(defun mymerge( L K)
(cond 
 ( (null K) L)
 ( (null L) K)
 ( (< (car L) (car K) ) (cons (car L) (mymerge (cdr L) K)))
 ( (< (car K) (car L) ) (cons (car K) (mymerge L (cdr K))))
 (t (cons (car L) (mymerge (cdr L) (cdr K))))
)
)


;;7c
;;c) Write a function to return the set of all the atoms of a list.
;; Exemplu: (1 (2 (1 3 (2 4) 3) 1) (1 4)) ==> (1 2 3 4)
(defun is_member (L e)
(cond
    ( (null L) nil)
    ( (atom L) (equal L e) )
    ( (is_member (car L) e) t)
    ( t (is_member (cdr L) e))

)
)

(defun return_set (L)
(cond
 ( (null L) nil)
 ( (is_member (cdr L) (car L)) (return_set (cdr L)))
 ( t (cons (car L) (return_set (cdr L))))

)
)
;;7d) Write a function to test whether a linear list is a set

(defun test_set (L)
(cond
 ( (null L) t)
 ( (appears (cdr L) (car L)) nil)
 (t (test_set (cdr L)))
)
)

;;8d
;;Write a function to return the sum of all numerical atoms in a list at superficial level.
(defun sum_superficial (L c)
(cond
 ( (null L) c)
 ( (atom (car L))
   (cond
     ( (numberp (car L)) (sum_superficial (cdr L) (+ c (car L))))
     (t (sum_superficial (cdr L) c))
))
(t (sum_superficial (cdr L) c))
)
)

;;9c
;;Write a function to determines the sum of two numbers in list representation, and returns the
;;corresponding decimal number, without transforming the representation of the number from list to
;;number.



;;9d
;; Write a function to return the greatest common divisor of all numbers in a linear list
(defun gcd_el (a b)
(cond
 ( (= a 0) b)
 ( (= b 0) a)
 ( (< a b) (gcd a (- b a)))
 ( (< b a) (gcd (- a b) b))
 (t a)
)
)

(defun gcd_list(L c)
(cond
 ( (null L) c)
 ( (not (numberp (car L))) (gcd_list (cdr L) c))
 ( t (gcd_list (cdr L) (gcd_el c (car L))))
)
)
(defun main_gcd (L)
  (gcd_list L (car L)))


;;10d
;;Write a function to produce the list of pairs (atom n), where atom appears for n times in the parameter
;;list. Example:
;; (A B A B A C A) --> ((A 4) (B 2) (C 1)).
(defun count_occ (L e c)
(cond
 ( (null L) c)
 ( (equal (car L) e) (count_occ (cdr L) e (+ c 1)))
 ( t (count_occ (cdr L) e c))
)
)
(defun remove_all (L e)
  (cond
    ((null L) nil)
    ((equal (car L) e) (remove_all (cdr L) e))
    (t (cons (car L) (remove_all (cdr L) e)))))

(defun make_pairs (L)
  (cond
    ((null L) nil)
    (t
     (cons
      (list (car L)
            (count_occ L (car L) 0))
      (make_pairs (remove_all (cdr L) (car L)))))))

;;11c
;;c) Remove all occurrences of a maximum numerical element from a nonlinear list
(defun max_of_2 ( a b)
(cond
 ( (> a b) a)
 ( t b)
)
)

(defun max_list (L c)
(cond
 ( (null L) c)
 ( (atom (car L))
     (cond
       ( (numberp (car L)) (max_list (cdr L) (max_of_2 c (car L))))
       (t (max_list (cdr L) c))
     ))
 ( t  (max_list (cdr L) (max_of_2 c (max_list (car L) 0))))
))

(defun mainMaxAllLevel (L)
  (max_list L 0))

(defun allOccMax_aux (L m)
  (cond
    ((null L) nil)

    ((atom (car L))
     (cond
       ((and (numberp (car L)) (equal (car L) m))
        (allOccMax_aux (cdr L) m))
       (t
        (cons (car L) (allOccMax_aux (cdr L) m)))))

    (t
     (cons (allOccMax_aux (car L) m)
           (allOccMax_aux (cdr L) m)))))
(defun allOccMax (L)
  (allOccMax_aux L (mainMaxAllLevel L)))

;;13c
;;c) Remove all occurrences of the minimum  numerical element from a nonlinear list
(defun min_of_2 ( a b)
(cond
 ( (> a b) b)
 ( t a)
)
)

(defun min_list (L c)
(cond
 ( (null L) c)
 ( (atom (car L))
     (cond
       ( (numberp (car L)) (min_list (cdr L) (min_of_2 c (car L))))
       (t (min_list (cdr L) c))
     ))
 ( t  (min_list (cdr L) (min_of_2 c (min_list (car L) (car (car L))))))
))

(defun mainMinAllLevel (L)
  (min_list L (car L)))


;;15d
;;Write a function to test the equality of two sets, without using the difference of two sets.
;;Write a function to test the equality of two sets, without using the difference of two sets.

(defun subset_set (A B)
  (cond
    ((null A) t)
    ((appears  B (car A) ) (subset_set (cdr A) B))
    (t nil)))

(defun equality_sets (A B)
(cond
 ( (and (null A) (null B)) t)
 ( (null A) t)
 ( (not (appears B  (car A) )) nil )
(t (equality_sets (cdr A) B))
)
)


;;14d
;;Build a list which contains positions of a minimum numeric element from a given linear list.
(defun min_2_nr (a b)
(cond
 ( ( < a b) a)
 (t b)
)
)

(defun min_linear_list (L c)
(cond
 ( ( null L) c)
 ( (numberp (car L)) (min_linear_list (cdr L) (min_2_nr c (car L))))
 (t (min_linear_list (cdr L) c))
)
)

(defun main_min_linear (L)
  ( min_linear_list L (car L)))

(defun pos_min_element (L pos m)
(cond
 ( (null L) nil)
 ( (equal (car L) m) (cons pos (pos_min_element (cdr L) (+ pos 1 ) m)))
 (t (pos_min_element (cdr L) (+ pos 1) m))
)
)

(defun main_pos_min_el (L)
  ( pos_min_element L 1 (main_min_linear L)))


;;14c
;;Write a function to sort a linear list with keeping the double values.
(defun my_append (L K)
(cond
 ( (null L) K)
 ( t (cons (car L) (my_append (cdr L) K)))
)
)
(defun insert_value (L e)
(cond
 ( (null L) (list e))
 ( (<= e (car L))(my_append (my_append (list e) (list (car L))) (cdr L)))
 (t (cons (car L) (insert_value (cdr L) e)))

)
)

(defun sort_list_doubles (L)
(cond
 ( (null L) nil)
 ( t (insert_value (sort_list_doubles (cdr L)) (car L)))
)
)

;;12d
;; Write a function to return T if a list has an even number of elements on the first level, and NIL on the
;;contrary case, without counting the elements of the list.
(defun even_length (L)
(cond
 ( (null L) t)
 ( (null (cdr L)) nil)
 ( t (even_length (cddr L)))
)
)

;;10c
;;Write a function to compute the result of an arithmetic expression memorised
 ;;in preorder on a stack. Examples:
 ;;(+ 1 3) ==> 4 (1 + 3)
 ;;(+ * 2 4 3) ==> 11 [((2 * 4) + 3)
 ;;(+ * 2 4 - 5 * 2 2) ==> 9 ((2 * 4) + (5 - (2 * 2))
(defun my_reverse (L)
(cond
 ( (null L) nil)
 ( t (my_append (my_reverse (cdr L)) (list (car L))))))

(defun apply_op (op a b)
(cond
 ( (equal op '+) (+ a b))
 ( (equal op '-) (- a b))
 ( (equal op '*) (* a b))
 ( (equal op '/) (/ a b))
))


(defun compute_stack (L stack)
(cond
 ( (null L) (car stack))
 ( (numberp (car L)) (compute_stack (cdr L) (cons (car L) stack)))
 ( t (compute_stack (cdr L) (cons (apply_op (car L) (cadr stack) (car stack)) (cddr stack))))
))

(defun eval_prefix (L)
  ( compute_stack (my_reverse L) nil))

;;9c
;; Write a function to determines the sum of two numbers in list representation, and returns the
;;corresponding decimal number, without transforming the representation of the number from list to
;;number


(defun sum_digits (A B)
 ( my_reverse( add_digits (my_reverse A) (my_reverse B) 0)))

(defun add_digits (A B carry)
(cond
 ( (and (null A) (null B))
   (cond
    ( (= carry 0) nil)
    (t (list carry))
    ))
 ( (null A) (add_digits (list 0) B carry))
 ( (null B) (add_digits A (list 0) carry))
 (t (cons (mod (+  (car A) (car B) carry) 10) (add_digits (cdr A) (cdr B) (floor (+ (car A) (car B) carry) 10))))

)
)
;;8c
;; Write a function to return the list of the first elements of all list elements of a given list with an odd
;;number of elements at superficial level. Example:
 ;;(1 2 (3 (4 5) (6 7)) 8 (9 10 11)) => (1 3 9).
(defun odd_length (L)
  (cond
   ( (null L) nil)
   ( (null (cdr L)) t)
   ( t (odd_length (cddr L)))))

(defun first_of_odd (L)
  (cond
    ((null L) nil)

    ((atom (car L))
     (cons (car L) (first_of_odd (cdr L))))

    ((odd_length (car L))
     (cons (car (car L))
           (first_of_odd (cdr L))))

    (t
     (first_of_odd (cdr L)))))

;;7b
;; Write a function to determine the successor of a number represented digit by digit as a list, without
;;transforming the representation of the number from list to number. Example: (1 9 3 5 9 9) --> (1 9 3 6 0 0)

(defun successor (L)
  ( my_reverse (add_one ( my_reverse L) 1)))

(defun add_one (L carry)
 (cond
  ((null L) 
    (cond
     ( (= carry 0) nil)
     ( t (list carry))
     ) )
  (t ( cons (mod (+ (car L)   carry) 10) (add_one (cdr L) (floor (+ (car L)  carry ) 10))))
)

)
