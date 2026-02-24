;;pb8 ;;return the list od nodes inorder root left right

(defun my_append (L K)
  (cond
   ( (null L) k)
   ( t (cons (car L) (my_append (cdr L) k)))

)
)


(defun inorder (tree)
(cond
 ( (null tree) nil)
 (  (null (cdr tree)) (list (car tree)))
 ( t (my_append (my_append (list (car tree)) (inorder (cadr tree))) (inorder (caddr tree))))
)
)
;;15 nodes in postorder left righ root
(defun postorder (tree)
(cond
 ( (null tree) nil)
 (  (null (cdr tree)) (list (car tree)))
 ( t (my_append (my_append  (postorder (cadr tree)) (postorder (caddr tree))) (list (car tree))))
)
)


;;12 nodes in preorder left root right
(defun preorder (tree)
(cond
 ( (null tree) nil)
 (  (null (cdr tree)) (list (car tree)))
 ( t (my_append (my_append  (preorder (cadr tree)) (list (car tree))) (preorder (caddr tree))))
)
)


;;10 level of a node x in a tree
(defun level-in (tree node)
(cond
 ( (null tree) -1)
 ( (equal (car tree) node) 0)
 ( t (level-in-children (cdr tree) node))
)
)

(defun level-in-children (L node)
(cond
 ( (null L ) -1)
 ( (not (equal (level-in (car L) node ) -1)) (+ (level-in (car L) node ) 1))
 ( t (level-in-children (cdr L) node))

)
)

;;13 path to a given node
(defun path-to (tree node)
  (cond
   ( (null tree) nil)
   ( (equal (car tree) node) (list node))
   ( (path-to (cadr tree) node) ( cons (car tree) (path-to (cadr tree) node)))
   ( (path-to (caddr tree) node ) (cons (car tree) (path-to (caddr tree) node)))
)
)

;;4 convert from type 2 to type 1
(defun convert (tree)
(cond
  ( (null tree) nil)
  ( t (my_append (my_append (list (car tree)) (list  (count_children (cdr tree)))) (convert-children (cdr tree))))
)
)

(defun convert-children (L)
  (cond
   ( (null L) nil)
   ( t (my_append (convert (car L)) (convert-children (cdr L))))

)
)

(defun count_children (tree)
(cond
 ( (null tree) 0)
 ( t (+ 1 (count_children (cdr tree))))

)
)
 

;;return if a tree is balanced or not
;;(diff of depth of two subtrees is equal to 1)
(defun modul_diff (a b)
  (cond
   ( (> a b) (- a b))
   (t (- b a))
)
)

(defun depth (tree)
(cond
 ( (null tree) 0)
 ( (null (cdr tree)) 1)
 ( ( > (depth (cadr tree)) (depth (caddr tree))) ( + (depth (cadr tree)) 1))
 ( t (+ (depth (caddr tree)) 1))
)
)

(defun is-balanced (tree)
  (cond
    ((null tree) t)
    ((> (modul_diff (depth (cadr tree))
                    (depth (caddr tree)))
        1)
     nil)
    ((and (is-balanced (cadr tree))
          (is-balanced (caddr tree)))
     t)
    ))
