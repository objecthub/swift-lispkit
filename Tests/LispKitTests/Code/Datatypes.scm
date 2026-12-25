;;; Datatypes.scm
;;; Regression test data
;;;
;;; Author: Matthias Zenger
;;; Copyright © 2017 ObjectHub. All rights reserved.
;;;
;;; Licensed under the Apache License, Version 2.0 (the "License");
;;; you may not use this file except in compliance with the License.
;;; You may obtain a copy of the License at
;;;
;;;      http://www.apache.org/licenses/LICENSE-2.0
;;;
;;; Unless required by applicable law or agreed to in writing, software
;;; distributed under the License is distributed on an "AS IS" BASIS,
;;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;;; See the License for the specific language governing permissions and
;;; limitations under the License.

(
  "Binary tree type"
  (1700 3 60)
  (import (lispkit datatype))
  (define-datatype binary-tree
    (leaf val)
    (node left right))
  (define bt1 (leaf 17))
  (define bt2 (node (node (leaf 1) (leaf 2)) (leaf 3)))
  (define bt3 (node (node (leaf 1) (node (leaf 2) (leaf 4))) (leaf 5)))
  (define (match-bt bt)
    (match bt
      ((node (node (leaf x) (leaf y)) _) (+ x y))
      ((node (node (leaf x) _) (leaf y)) (* (+ x y) 10))
      ((leaf x)                          (* x 100))
      (else                              0)))
  (list (match-bt bt1)
        (match-bt bt2)
        (match-bt bt3))
)

(
  "List type"
  (0 2 5 50 1000)
  (define-datatype my-list my-list?
    (nil)
    (chain a b))
  (define ml1 (nil))
  (define ml2 (chain 2 (nil)))
  (define ml3 (chain 2 (chain 3 (nil))))
  (define ml4 (chain 2 (chain 3 (chain 4 (nil)))))
  (define (match-ml ml)
    (match ml
      ((nil)                     0)
      ((chain a (nil))           a)
      ((chain a (chain b (nil))) (+ a b))
      ((chain a (chain b _))     (* (+ a b) 10))
      (else                      1000)))
  (list (match-ml ml1)
        (match-ml ml2)
        (match-ml ml3)
        (match-ml ml4)
        (match-ml bt2))
)

(
  "Datatype predicates"
  (#t #t #f #f #f #f)
  (list (my-list? ml1) (my-list? ml4) (my-list? bt1) (my-list? bt3) (my-list? 12) (my-list? '(a)))
)

(
  "Patterns bound with as"
  ((1 1 2) (17 #t) (1 2 3 node))
  (list (match '(1 2) ((list (x as y) z) (list x y z)))
        (match bt1 (((leaf x) as t) (list x (eq? t bt1))))
        (match bt2
          ((node ((node (leaf x) (leaf y)) as left) (leaf z))
            (list x y z (match left ((node _ _) 'node) (else 'other))))))
)

(
  "List patterns with mismatching lengths"
  (empty (one 1) (two 1 2) (many 1 2 (3 4)) other other)
  (define (match-list x)
    (match x
      ((list) 'empty)
      ((list a) (list 'one a))
      ((list a b) (list 'two a b))
      ((list a b . r) (list 'many a b r))
      (else 'other)))
  (list (match-list '())
        (match-list '(1))
        (match-list '(1 2))
        (match-list '(1 2 3 4))
        (match-list 5)
        (match-list "abc"))
)

(
  "Nested list patterns"
  (6 flat 2 0 none)
  (list (match '((1 2) 3) ((list (list a) b) 'short) ((list (list a b) c) (+ a b c)))
        (match '(1 2) ((list (list a) b) 'nested) (else 'flat))
        (match '(1 . 2) ((list a) 'one) ((list a . b) b))
        (match '() ((list 'a) 1) (else 0))
        (match '(1) ((list _ _) 'two) ((list ,(+ 1 1)) 'one) (else 'none)))
)

(
  "Vectors that contain themselves can be serialized"
  (#t #t #t)
  (import (lispkit serialize))
  (define cyclic-vector (vector 1 2 '()))
  (vector-set! cyclic-vector 1 cyclic-vector)
  (vector-set! cyclic-vector 2 (list 'a cyclic-vector))
  (define (roundtrip x) (deserialize (serialize x)))
  (let ((v (roundtrip cyclic-vector)))
    (list (serializable? cyclic-vector)
          (eq? v (vector-ref v 1))
          (eq? v (cadr (vector-ref v 2)))))
)

(
  "Hash tables that contain themselves can be serialized"
  (#t #t)
  (define cyclic-table (make-equal-hashtable))
  (hashtable-set! cyclic-table "self" cyclic-table)
  (let ((h (roundtrip cyclic-table)))
    (list (serializable? cyclic-table)
          (eq? h (hashtable-ref h "self" #f))))
)

(
  "Procedures cannot be serialized"
  (#f #f #f #f #f)
  (define cyclic-with-proc (vector 1 car))
  (vector-set! cyclic-with-proc 0 cyclic-with-proc)
  (list (serializable? car)
        (serializable? (list 1 2 car))
        (serializable? (cons 1 car))
        (serializable? (vector 1 (list car)))
        (serializable? cyclic-with-proc))
)

(
  "Serialization keeps the identity of objects"
  (#t #t #f ("xbc" "xbc") ("xbc" "abc"))
  (define (change-first strs)
    (string-set! (car strs) 0 #\x)
    strs)
  (let* ((vec     (vector 1 2))
         (str     (string-copy "abc"))
         (vecs    (roundtrip (list vec vec)))
         (same    (roundtrip (list str str)))
         (equal   (roundtrip (list str (string-copy str)))))
    (list (eq? (car vecs) (cadr vecs))
          (eq? (car same) (cadr same))
          (eq? (car equal) (cadr equal))
          (change-first same)
          (change-first equal)))
)

(
  "Long lists can be serialized"
  (#t #f 10000)
  (define long-list (iota 10000))
  (list (serializable? long-list)
        (serializable? (append long-list (list car)))
        (length (roundtrip long-list)))
)
