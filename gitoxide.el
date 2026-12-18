;;; gitoxide.el --- Read Git repositories through gitoxide -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel Nagy
;;
;; Author: Daniel Nagy <https://github.com/nagy>
;; Maintainer: Daniel Nagy <danielnagy@posteo.de>
;; Created: January 1, 2026
;; Version: 0.1.0
;; Homepage: https://github.com/nagy/emacs-gitoxide
;; Package-Requires: ((emacs "31.1"))
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Keywords: vc tools

;; This file is NOT part of GNU Emacs.
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Read-only Emacs bindings for gitoxide.  `gitoxide-core.el' exposes the
;; dynamic module's raw functions; this file wraps repositories, commits,
;; trees, tree entries, signatures, refs, blobs and tags in
;; `cl-defstruct' types whose fields are resolved lazily from their opaque
;; module handles.
;;
;; Record structs implement `map.el' over their slots.  Trees implement
;; `map.el' over entry names and `seq.el' over entries; refs and revwalks
;; implement `seq.el' as collections; revwalks advance lazily.  `map-put!'
;; changes Lisp-side slots only and never writes to the repository.

;;; Code:

(require 'cl-lib)
(require 'gv)
(require 'map)
(require 'seq)
(require 'gitoxide-core)

(declare-function gitoxide-core-open "ext:gitoxide-core-module" (path))
(declare-function gitoxide-core-discover "ext:gitoxide-core-module" (path))
(declare-function gitoxide-core-repository-git-dir "ext:gitoxide-core-module" (repo))
(declare-function gitoxide-core-repository-workdir "ext:gitoxide-core-module" (repo))
(declare-function gitoxide-core-repository-bare-p "ext:gitoxide-core-module" (repo))
(declare-function gitoxide-core-repository-shallow-p "ext:gitoxide-core-module" (repo))
(declare-function gitoxide-core-repository-state "ext:gitoxide-core-module" (repo))
(declare-function gitoxide-core-head-name "ext:gitoxide-core-module" (repo))
(declare-function gitoxide-core-head-id "ext:gitoxide-core-module" (repo))
(declare-function gitoxide-core-head-detached-p "ext:gitoxide-core-module" (repo))
(declare-function gitoxide-core-head-unborn-p "ext:gitoxide-core-module" (repo))
(declare-function gitoxide-core-rev-parse "ext:gitoxide-core-module" (repo spec))
(declare-function gitoxide-core-object-kind "ext:gitoxide-core-module" (repo oid))
(declare-function gitoxide-core-peel-commit "ext:gitoxide-core-module" (repo oid))
(declare-function gitoxide-core-peel-tree "ext:gitoxide-core-module" (repo oid))
(declare-function gitoxide-core-peel-blob "ext:gitoxide-core-module" (repo oid))
(declare-function gitoxide-core-find-commit "ext:gitoxide-core-module" (repo oid))
(declare-function gitoxide-core-find-tree "ext:gitoxide-core-module" (repo oid))
(declare-function gitoxide-core-find-blob "ext:gitoxide-core-module" (repo oid))
(declare-function gitoxide-core-find-tag "ext:gitoxide-core-module" (repo oid))
(declare-function gitoxide-core-refs "ext:gitoxide-core-module" (repo prefix))
(declare-function gitoxide-core-refs-length "ext:gitoxide-core-module" (refs))
(declare-function gitoxide-core-refs-elt "ext:gitoxide-core-module" (refs index))
(declare-function gitoxide-core-ref-name "ext:gitoxide-core-module" (ref))
(declare-function gitoxide-core-ref-id "ext:gitoxide-core-module" (ref))
(declare-function gitoxide-core-ref-symbolic-target "ext:gitoxide-core-module" (ref))
(declare-function gitoxide-core-commit-id "ext:gitoxide-core-module" (commit))
(declare-function gitoxide-core-commit-tree-id "ext:gitoxide-core-module" (commit))
(declare-function gitoxide-core-commit-parent-ids "ext:gitoxide-core-module" (commit))
(declare-function gitoxide-core-commit-author "ext:gitoxide-core-module" (commit))
(declare-function gitoxide-core-commit-committer "ext:gitoxide-core-module" (commit))
(declare-function gitoxide-core-commit-message "ext:gitoxide-core-module" (commit))
(declare-function gitoxide-core-commit-encoding "ext:gitoxide-core-module" (commit))
(declare-function gitoxide-core-signature-name "ext:gitoxide-core-module" (signature))
(declare-function gitoxide-core-signature-email "ext:gitoxide-core-module" (signature))
(declare-function gitoxide-core-signature-time "ext:gitoxide-core-module" (signature))
(declare-function gitoxide-core-signature-offset "ext:gitoxide-core-module" (signature))
(declare-function gitoxide-core-tree-id "ext:gitoxide-core-module" (tree))
(declare-function gitoxide-core-tree-length "ext:gitoxide-core-module" (tree))
(declare-function gitoxide-core-tree-elt "ext:gitoxide-core-module" (tree index))
(declare-function gitoxide-core-tree-entry-index "ext:gitoxide-core-module" (tree name))
(declare-function gitoxide-core-tree-entry-name "ext:gitoxide-core-module" (entry))
(declare-function gitoxide-core-tree-entry-mode "ext:gitoxide-core-module" (entry))
(declare-function gitoxide-core-tree-entry-kind "ext:gitoxide-core-module" (entry))
(declare-function gitoxide-core-tree-entry-id "ext:gitoxide-core-module" (entry))
(declare-function gitoxide-core-blob-id "ext:gitoxide-core-module" (blob))
(declare-function gitoxide-core-blob-size "ext:gitoxide-core-module" (blob))
(declare-function gitoxide-core-blob-bytes "ext:gitoxide-core-module" (blob))
(declare-function gitoxide-core-tag-id "ext:gitoxide-core-module" (tag))
(declare-function gitoxide-core-tag-name "ext:gitoxide-core-module" (tag))
(declare-function gitoxide-core-tag-target-id "ext:gitoxide-core-module" (tag))
(declare-function gitoxide-core-tag-target-kind "ext:gitoxide-core-module" (tag))
(declare-function gitoxide-core-tag-message "ext:gitoxide-core-module" (tag))
(declare-function gitoxide-core-tag-has-tagger "ext:gitoxide-core-module" (tag))
(declare-function gitoxide-core-tag-tagger "ext:gitoxide-core-module" (tag))
(declare-function gitoxide-core-revwalk "ext:gitoxide-core-module" (repo tip sort first-parent))
(declare-function gitoxide-core-revwalk-elt "ext:gitoxide-core-module" (revwalk index))
(declare-function gitoxide-core-revwalk-length "ext:gitoxide-core-module" (revwalk))
(declare-function gitoxide-core-revwalk-cached-length "ext:gitoxide-core-module" (revwalk))
(declare-function gitoxide-core-revwalk-copy "ext:gitoxide-core-module" (revwalk))

(defconst gitoxide--unset (make-symbol "gitoxide--unset")
  "Sentinel for a lazily computed struct slot.")

(cl-defstruct (gitoxide-repository
               (:conc-name gitoxide-repository--))
  "A read-only git repository and its lazy snapshot fields."
  handle
  (git-dir gitoxide--unset)
  (workdir gitoxide--unset)
  (bare gitoxide--unset)
  (shallow gitoxide--unset)
  (state gitoxide--unset)
  (head-name gitoxide--unset)
  (head-id gitoxide--unset)
  (detached gitoxide--unset)
  (unborn gitoxide--unset))

(cl-defstruct (gitoxide-commit
               (:conc-name gitoxide-commit--))
  "A Git commit handle and its lazy decoded metadata."
  handle repository
  (id gitoxide--unset)
  (tree-id gitoxide--unset)
  (parent-ids gitoxide--unset)
  (author gitoxide--unset)
  (committer gitoxide--unset)
  (message gitoxide--unset)
  (encoding gitoxide--unset))

(cl-defstruct (gitoxide-tree
               (:conc-name gitoxide-tree--))
  "A Git tree handle, its repository and lazy object id."
  handle repository
  (id gitoxide--unset))

(cl-defstruct (gitoxide-tree-entry
               (:conc-name gitoxide-tree-entry--))
  "A lazy Git tree entry."
  handle repository
  (name gitoxide--unset)
  (mode gitoxide--unset)
  (kind gitoxide--unset)
  (id gitoxide--unset))

(cl-defstruct (gitoxide-signature
               (:conc-name gitoxide-signature--))
  "A lazy Git author, committer or tagger signature."
  handle
  (name gitoxide--unset)
  (email gitoxide--unset)
  (time gitoxide--unset)
  (offset gitoxide--unset))

(cl-defstruct (gitoxide-ref
               (:conc-name gitoxide-ref--))
  "A lazy Git reference snapshot."
  handle repository
  (name gitoxide--unset)
  (id gitoxide--unset)
  (symbolic-target gitoxide--unset))

(cl-defstruct (gitoxide-refs
               (:conc-name gitoxide-refs--))
  "A sequence of Git references."
  handle repository)

(cl-defstruct (gitoxide-blob
               (:conc-name gitoxide-blob--))
  "A lazy Git blob handle and its size."
  handle repository
  (id gitoxide--unset)
  (size gitoxide--unset))

(cl-defstruct (gitoxide-tag
               (:conc-name gitoxide-tag--))
  "A lazy annotated Git tag."
  handle repository
  (id gitoxide--unset)
  (name gitoxide--unset)
  (target-id gitoxide--unset)
  (target-kind gitoxide--unset)
  (tagger gitoxide--unset)
  (message gitoxide--unset))

(cl-defstruct (gitoxide-revwalk
               (:conc-name gitoxide-revwalk--))
  "A lazy sequence of commits reachable from a tip."
  handle repository)

(defun gitoxide--copy-struct (struct)
  "Return a shallow copy of STRUCT.
STRUCT is one of the `gitoxide' record or collection structs."
  (if (gitoxide-repository-p struct)
      (copy-gitoxide-repository struct)
    (if (gitoxide-commit-p struct)
        (copy-gitoxide-commit struct)
      (if (gitoxide-tree-p struct)
          (copy-gitoxide-tree struct)
        (if (gitoxide-tree-entry-p struct)
            (copy-gitoxide-tree-entry struct)
          (if (gitoxide-signature-p struct)
              (copy-gitoxide-signature struct)
            (if (gitoxide-ref-p struct)
                (copy-gitoxide-ref struct)
              (if (gitoxide-refs-p struct)
                  (copy-gitoxide-refs struct)
                (if (gitoxide-blob-p struct)
                    (copy-gitoxide-blob struct)
                  (if (gitoxide-tag-p struct)
                      (copy-gitoxide-tag struct)
                    (copy-gitoxide-revwalk struct)))))))))))

(defmacro gitoxide--define-lazy-accessors (type &rest slots)
  "Define lazy public accessors for struct TYPE from SLOTS.
Each element of SLOTS is (SLOT COMPUTE); COMPUTE is evaluated with OBJECT
bound and yields the slot value."
  `(progn
     ,@(mapcar
        (lambda (spec)
          (let* ((slot (car spec))
                 (compute (cadr spec))
                 (public (intern (format "%s-%s" type slot)))
                 (internal (intern (format "%s--%s" type slot)))
                 (setter (intern (format "%s--set-%s" type slot))))
            `(progn
               (defun ,setter (object value)
                 ,(format "Set OBJECT's %s slot to VALUE." slot)
                 (setf (,internal object) value))
               (defun ,public (object)
                 ,(format "Return OBJECT's %s value, computing it on demand." slot)
                 (let ((value (,internal object)))
                   (if (eq value gitoxide--unset)
                       (let ((computed (progn ,compute)))
                         (setf (,internal object) computed)
                         computed)
                     value)))
               (gv-define-simple-setter ,public ,setter t))))
        slots)))

(defun gitoxide--map-elt-by-test (key map default testfn)
  "Look up KEY in MAP, returning DEFAULT unless TESTFN matches a key."
  (catch 'gitoxide--map-found
    (map-do (lambda (candidate value)
              (when (funcall testfn candidate key)
                (throw 'gitoxide--map-found value)))
            map)
    default))

(defmacro gitoxide--define-map (type keys)
  "Define map.el methods for struct TYPE over its slot symbols KEYS.
Every key in KEYS must have a TYPE-KEY accessor."
  `(progn
     (cl-defmethod mapp ((_map ,type))
       ,(format "Return non-nil because %s instances are maps." type)
       t)
     (cl-defmethod map-do (function (map ,type))
       ,(format "Call FUNCTION on each slot of the %s MAP." type)
       ,@(mapcar (lambda (key)
                   `(funcall function ',key (,(intern (format "%s-%s" type key)) map)))
                 keys)
       nil)
     (cl-defmethod map-elt ((map ,type) key &optional default testfn)
       ,(format "Return MAP's value for KEY, or DEFAULT when absent.")
       (if testfn
           (gitoxide--map-elt-by-test key map default testfn)
         (pcase key
           ,@(mapcar (lambda (key)
                       `(',key (,(intern (format "%s-%s" type key)) map)))
                     keys)
           (_ default))))
     (cl-defmethod map-put! ((map ,type) key value &optional _testfn)
       ,(format "Set MAP's slot KEY to VALUE, or signal a user error.")
       (pcase key
         ,@(mapcar (lambda (key)
                     `(',key (setf (,(intern (format "%s-%s" type key)) map) value)))
                   keys)
         (_ (user-error "Cannot write key %S to %s" key ',type))))
     (cl-defmethod map-delete ((_map ,type) key)
       ,(format "Signal a user error: %s maps cannot delete keys." type)
       (user-error "Cannot delete key %S from %s" key ',type))
     (cl-defmethod map-copy ((map ,type))
       ,(format "Return a shallow copy of the %s MAP." type)
       (gitoxide--copy-struct map))))

(defun gitoxide--seq-subseq (sequence start end length elt)
  "Return elements of SEQUENCE from START to END.
LENGTH and ELT are functions returning its length and indexed element."
  (let* ((len (funcall length sequence))
         (start (if (< start 0) (+ len start) start))
         (end (cond ((null end) len)
                    ((< end 0) (+ len end))
                    (t end))))
    (when (or (< start 0) (> start len))
      (error "Start index out of bounds: %s" start))
    (when (or (< end start) (> end len))
      (error "End index out of bounds: %s" end))
    (let (result)
      (dotimes (offset (- end start))
        (push (funcall elt sequence (+ start offset)) result))
      (nreverse result))))

(defun gitoxide--seq-take (sequence n elt)
  "Return SEQUENCE's first N elements using ELT."
  (let ((limit (max n 0))
        (index 0)
        result)
    (while (and (< index limit) (let ((element (funcall elt sequence index)))
                                  (when element (push element result) t)))
      (setq index (1+ index)))
    (nreverse result)))

(defun gitoxide--seq-drop (sequence n elt)
  "Return the elements of SEQUENCE after N using ELT."
  (let* ((start (max n 0))
         (index start)
         (element (funcall elt sequence start))
         result)
    (while element
      (push element result)
      (setq index (1+ index)
            element (funcall elt sequence index)))
    (nreverse result)))

(defun gitoxide--revwalk-subseq (sequence start end)
  "Return commits of REVWALK SEQUENCE from START to END lazily."
  (let* ((need-length (or (< start 0) (and end (< end 0))))
         (len (when need-length (gitoxide--revwalk-length sequence)))
         (start (if (< start 0) (+ len start) start))
         (end (cond ((null end) nil)
                    ((< end 0) (+ len end))
                    (t end))))
    (when (< start 0)
      (error "Start index out of bounds: %s" start))
    (when (and end (< end start))
      (error "End index out of bounds: %s" end))
    (when (and (> start 0) (null (gitoxide--revwalk-elt sequence (1- start))))
      (error "Start index out of bounds: %s" start))
    (let ((index start)
          (exhausted nil)
          result)
      (while (and (or (null end) (< index end)) (not exhausted))
        (let ((element (gitoxide--revwalk-elt sequence index)))
          (if element
              (progn
                (push element result)
                (setq index (1+ index)))
            (setq exhausted t))))
      (when (and end (< index end))
        (error "End index out of bounds: %s" end))
      (nreverse result))))

(defmacro gitoxide--define-seq (type elt length copy &optional subseq)
  "Define seq.el methods for collection TYPE.
ELT, LENGTH and COPY are functions for element, length and fresh copy;
SUBSEQ optionally names a custom subseq function."
  `(progn
     (cl-defmethod seqp ((_sequence ,type))
       ,(format "Return non-nil because %s instances are sequences." type)
       t)
     (cl-defmethod seq-elt ((sequence ,type) n)
       ,(format "Return element N of the %s SEQUENCE, or nil out of range." type)
       (,elt sequence n))
     (cl-defmethod seq-length ((sequence ,type))
       ,(format "Return the number of elements in the %s SEQUENCE." type)
       (,length sequence))
     (cl-defmethod seq-do (function (sequence ,type))
       ,(format "Call FUNCTION on each element of the %s SEQUENCE." type)
       (let ((index 0)
             (element (,elt sequence 0)))
         (while element
           (funcall function element)
           (setq index (1+ index)
                 element (,elt sequence index))))
       sequence)
     (cl-defmethod seq-subseq ((sequence ,type) start &optional end)
       ,(format "Return elements of the %s SEQUENCE from START to END." type)
       ,(if subseq
            `(,subseq sequence start end)
          `(gitoxide--seq-subseq sequence start end (function ,length) (function ,elt))))
     (cl-defmethod seq-take ((sequence ,type) n)
       ,(format "Return the first N elements of the %s SEQUENCE as a list." type)
       (gitoxide--seq-take sequence n (function ,elt)))
     (cl-defmethod seq-drop ((sequence ,type) n)
       ,(format "Return the elements of the %s SEQUENCE after N as a list." type)
       (gitoxide--seq-drop sequence n (function ,elt)))
     (cl-defmethod seq-take-while (pred (sequence ,type))
       ,(format "Return elements of the %s SEQUENCE while PRED matches." type)
       (let ((index 0)
             result)
         (while (let ((element (,elt sequence index)))
                  (when (and element (funcall pred element))
                    (push element result)
                    t))
           (setq index (1+ index)))
         (nreverse result)))
     (cl-defmethod seq-drop-while (pred (sequence ,type))
       ,(format "Return elements of the %s SEQUENCE after PRED stops matching." type)
       (let ((index 0))
         (while (let ((element (,elt sequence index)))
                  (and element (funcall pred element)
                       (progn (setq index (1+ index)) t))))
         (gitoxide--seq-drop sequence index (function ,elt))))
     (cl-defmethod seq-remove-at-position ((sequence ,type) n)
       ,(format "Return the %s SEQUENCE without the element at position N." type)
       (let ((elements (seq-into sequence 'list)))
         (if (and (integerp n) (>= n 0) (< n (length elements)))
             (append (seq-subseq elements 0 n) (seq-subseq elements (1+ n)))
           (error "Index out of range: %S" n))))
     (cl-defmethod seq-reverse ((sequence ,type))
       ,(format "Return the elements of the %s SEQUENCE in reverse order." type)
       (reverse (seq-into sequence 'list)))
     (cl-defmethod seq-sort (pred (sequence ,type))
       ,(format "Return the elements of the %s SEQUENCE sorted by PRED." type)
       (sort (seq-into sequence 'list) pred))
     (cl-defmethod seq-copy ((sequence ,type))
       ,(format "Return a fresh copy of the %s SEQUENCE." type)
       (,copy sequence))
     (cl-defmethod seq-into-sequence ((sequence ,type))
       ,(format "Return the elements of the %s SEQUENCE as a list." type)
       (seq-into sequence 'list))
     (cl-defmethod seq-into ((sequence ,type) target)
       ,(format "Return the elements of the %s SEQUENCE as TARGET." type)
       (let (result)
         (seq-do (lambda (element) (push element result)) sequence)
         (seq-into (nreverse result) target)))))

(defun gitoxide--signature-from-handle (handle)
  "Build a `gitoxide-signature' from module HANDLE."
  (make-gitoxide-signature :handle handle))

(defun gitoxide--repository-from-handle (handle)
  "Build a `gitoxide-repository' from module HANDLE."
  (make-gitoxide-repository :handle handle))

(defun gitoxide--ref-from-handle (repository handle)
  "Build a `gitoxide-ref' from REPOSITORY and module HANDLE."
  (make-gitoxide-ref :handle handle :repository repository))

(defun gitoxide--refs-from-handle (repository handle)
  "Build a `gitoxide-refs' collection from REPOSITORY and module HANDLE."
  (make-gitoxide-refs :handle handle :repository repository))

(defun gitoxide--refs-length (refs)
  "Return the number of references in REFS."
  (gitoxide-core-refs-length (gitoxide-refs--handle refs)))

(defun gitoxide--refs-elt (refs index)
  "Return REFS's reference at INDEX, or nil when out of range."
  (when (and (integerp index) (>= index 0) (< index (gitoxide--refs-length refs)))
    (gitoxide--ref-from-handle
     (gitoxide-refs--repository refs)
     (gitoxide-core-refs-elt (gitoxide-refs--handle refs) index))))

(defun gitoxide--refs-copy (refs)
  "Return a copy of REFS."
  (copy-gitoxide-refs refs))

(defun gitoxide--commit-from-handle (repository handle)
  "Build a `gitoxide-commit' from REPOSITORY and module HANDLE."
  (make-gitoxide-commit :handle handle :repository repository))

(defun gitoxide--commit-from-oid (repository oid)
  "Build a `gitoxide-commit' for REPOSITORY and OID."
  (gitoxide--commit-from-handle
   repository
   (gitoxide-core-find-commit (gitoxide-repository--handle repository) oid)))

(defun gitoxide--tree-from-handle (repository handle)
  "Build a `gitoxide-tree' from REPOSITORY and module HANDLE."
  (make-gitoxide-tree :handle handle :repository repository))

(defun gitoxide--tree-from-oid (repository oid)
  "Build a `gitoxide-tree' for REPOSITORY and OID."
  (gitoxide--tree-from-handle
   repository
   (gitoxide-core-find-tree (gitoxide-repository--handle repository) oid)))

(defun gitoxide--tree-entry-from-handle (repository handle)
  "Build a `gitoxide-tree-entry' from REPOSITORY and module HANDLE."
  (make-gitoxide-tree-entry :handle handle :repository repository))

(defun gitoxide--tree-length (tree)
  "Return the number of entries in TREE."
  (gitoxide-core-tree-length (gitoxide-tree--handle tree)))

(defun gitoxide--tree-elt (tree index)
  "Return TREE's entry at INDEX, or nil when out of range."
  (when (and (integerp index) (>= index 0) (< index (gitoxide--tree-length tree)))
    (gitoxide--tree-entry-from-handle
     (gitoxide-tree--repository tree)
     (gitoxide-core-tree-elt (gitoxide-tree--handle tree) index))))

(defun gitoxide--tree-find (tree name)
  "Return TREE's entry named NAME, or nil when absent."
  (when-let* ((index (gitoxide-core-tree-entry-index (gitoxide-tree--handle tree) name)))
    (gitoxide--tree-elt tree index)))

(defun gitoxide--tree-copy (tree)
  "Return a copy of TREE."
  (copy-gitoxide-tree tree))

(defun gitoxide--blob-from-handle (repository handle)
  "Build a `gitoxide-blob' from REPOSITORY and module HANDLE."
  (make-gitoxide-blob :handle handle :repository repository))

(defun gitoxide--blob-from-oid (repository oid)
  "Build a `gitoxide-blob' for REPOSITORY and OID."
  (gitoxide--blob-from-handle
   repository
   (gitoxide-core-find-blob (gitoxide-repository--handle repository) oid)))

(defun gitoxide--tag-from-handle (repository handle)
  "Build a `gitoxide-tag' from REPOSITORY and module HANDLE."
  (make-gitoxide-tag :handle handle :repository repository))

(defun gitoxide--tag-from-oid (repository oid)
  "Build a `gitoxide-tag' for REPOSITORY and OID."
  (gitoxide--tag-from-handle
   repository
   (gitoxide-core-find-tag (gitoxide-repository--handle repository) oid)))

(defun gitoxide--revwalk-from-handle (repository handle)
  "Build a `gitoxide-revwalk' from REPOSITORY and module HANDLE."
  (make-gitoxide-revwalk :handle handle :repository repository))

(defun gitoxide--revwalk-length (revwalk)
  "Return the number of commits in REVWALK."
  (gitoxide-core-revwalk-length (gitoxide-revwalk--handle revwalk)))

(defun gitoxide--revwalk-elt (revwalk index)
  "Return REVWALK's commit at INDEX, or nil when exhausted."
  (when (and (integerp index) (>= index 0))
    (when-let* ((oid (gitoxide-core-revwalk-elt
                      (gitoxide-revwalk--handle revwalk) index)))
      (gitoxide--commit-from-oid (gitoxide-revwalk--repository revwalk) oid))))

(defun gitoxide--revwalk-copy (revwalk)
  "Return a fresh revwalk with the same options as REVWALK."
  (gitoxide--revwalk-from-handle
   (gitoxide-revwalk--repository revwalk)
   (gitoxide-core-revwalk-copy (gitoxide-revwalk--handle revwalk))))

(gitoxide--define-lazy-accessors gitoxide-repository
  (git-dir (gitoxide-core-repository-git-dir (gitoxide-repository--handle object)))
  (workdir (gitoxide-core-repository-workdir (gitoxide-repository--handle object)))
  (bare (gitoxide-core-repository-bare-p (gitoxide-repository--handle object)))
  (shallow (gitoxide-core-repository-shallow-p (gitoxide-repository--handle object)))
  (state (gitoxide-core-repository-state (gitoxide-repository--handle object)))
  (head-name (gitoxide-core-head-name (gitoxide-repository--handle object)))
  (head-id (gitoxide-core-head-id (gitoxide-repository--handle object)))
  (detached (gitoxide-core-head-detached-p (gitoxide-repository--handle object)))
  (unborn (gitoxide-core-head-unborn-p (gitoxide-repository--handle object))))

(gitoxide--define-lazy-accessors gitoxide-commit
  (id (gitoxide-core-commit-id (gitoxide-commit--handle object)))
  (tree-id (gitoxide-core-commit-tree-id (gitoxide-commit--handle object)))
  (parent-ids (gitoxide-core-commit-parent-ids (gitoxide-commit--handle object)))
  (author (gitoxide--signature-from-handle
           (gitoxide-core-commit-author (gitoxide-commit--handle object))))
  (committer (gitoxide--signature-from-handle
              (gitoxide-core-commit-committer (gitoxide-commit--handle object))))
  (message (gitoxide-core-commit-message (gitoxide-commit--handle object)))
  (encoding (gitoxide-core-commit-encoding (gitoxide-commit--handle object))))

(gitoxide--define-lazy-accessors gitoxide-tree
  (id (gitoxide-core-tree-id (gitoxide-tree--handle object))))

(gitoxide--define-lazy-accessors gitoxide-tree-entry
  (name (gitoxide-core-tree-entry-name (gitoxide-tree-entry--handle object)))
  (mode (gitoxide-core-tree-entry-mode (gitoxide-tree-entry--handle object)))
  (kind (gitoxide-core-tree-entry-kind (gitoxide-tree-entry--handle object)))
  (id (gitoxide-core-tree-entry-id (gitoxide-tree-entry--handle object))))

(gitoxide--define-lazy-accessors gitoxide-signature
  (name (gitoxide-core-signature-name (gitoxide-signature--handle object)))
  (email (gitoxide-core-signature-email (gitoxide-signature--handle object)))
  (time (gitoxide-core-signature-time (gitoxide-signature--handle object)))
  (offset (gitoxide-core-signature-offset (gitoxide-signature--handle object))))

(gitoxide--define-lazy-accessors gitoxide-ref
  (name (gitoxide-core-ref-name (gitoxide-ref--handle object)))
  (id (gitoxide-core-ref-id (gitoxide-ref--handle object)))
  (symbolic-target (gitoxide-core-ref-symbolic-target (gitoxide-ref--handle object))))

(gitoxide--define-lazy-accessors gitoxide-blob
  (id (gitoxide-core-blob-id (gitoxide-blob--handle object)))
  (size (gitoxide-core-blob-size (gitoxide-blob--handle object))))

(gitoxide--define-lazy-accessors gitoxide-tag
  (id (gitoxide-core-tag-id (gitoxide-tag--handle object)))
  (name (gitoxide-core-tag-name (gitoxide-tag--handle object)))
  (target-id (gitoxide-core-tag-target-id (gitoxide-tag--handle object)))
  (target-kind (gitoxide-core-tag-target-kind (gitoxide-tag--handle object)))
  (tagger (when (gitoxide-core-tag-has-tagger (gitoxide-tag--handle object))
            (gitoxide--signature-from-handle
             (gitoxide-core-tag-tagger (gitoxide-tag--handle object)))))
  (message (gitoxide-core-tag-message (gitoxide-tag--handle object))))

(gitoxide--define-map gitoxide-repository
  (git-dir workdir bare shallow state head-name head-id detached unborn))

(gitoxide--define-map gitoxide-commit
  (id tree-id parent-ids author committer message encoding))

(gitoxide--define-map gitoxide-tree-entry
  (name mode kind id))

(gitoxide--define-map gitoxide-signature
  (name email time offset))

(gitoxide--define-map gitoxide-ref
  (name id symbolic-target))

(gitoxide--define-map gitoxide-blob
  (id size))

(gitoxide--define-map gitoxide-tag
  (id name target-id target-kind tagger message))

(gitoxide--define-seq gitoxide-refs
  gitoxide--refs-elt gitoxide--refs-length gitoxide--refs-copy)

(gitoxide--define-seq gitoxide-revwalk
  gitoxide--revwalk-elt gitoxide--revwalk-length gitoxide--revwalk-copy
  gitoxide--revwalk-subseq)

(cl-defmethod seq-empty-p ((sequence gitoxide-revwalk))
  "Return non-nil when the revwalk SEQUENCE yields no commits."
  (null (gitoxide--revwalk-elt sequence 0)))

(cl-defmethod mapp ((_tree gitoxide-tree))
  "Return non-nil because a tree maps entry names to tree entries."
  t)

(cl-defmethod map-do (function (tree gitoxide-tree))
  "Call FUNCTION with each entry name and entry of TREE."
  (dotimes (index (gitoxide--tree-length tree))
    (let ((entry (gitoxide--tree-elt tree index)))
      (funcall function (gitoxide-tree-entry-name entry) entry)))
  nil)

(cl-defmethod map-elt ((tree gitoxide-tree) key &optional default testfn)
  "Return TREE's entry named KEY, or DEFAULT when absent.
With TESTFN, compare entry names using TESTFN."
  (if testfn
      (gitoxide--map-elt-by-test key tree default testfn)
    (if (stringp key)
        (or (gitoxide--tree-find tree key) default)
      default)))

(cl-defmethod map-keys ((tree gitoxide-tree))
  "Return the entry names of TREE in tree order."
  (let (names)
    (dotimes (index (gitoxide--tree-length tree))
      (push (gitoxide-tree-entry-name (gitoxide--tree-elt tree index)) names))
    (nreverse names)))

(cl-defmethod map-length ((tree gitoxide-tree))
  "Return the number of entries in TREE."
  (gitoxide--tree-length tree))

(cl-defmethod map-copy ((tree gitoxide-tree))
  "Return a copy of TREE."
  (copy-gitoxide-tree tree))

(cl-defmethod map-put! ((_tree gitoxide-tree) key _value &optional _testfn)
  "Signal a user error for KEY because git trees are read-only maps."
  (user-error "Cannot write key %S to gitoxide-tree" key))

(cl-defmethod map-delete ((_tree gitoxide-tree) key)
  "Signal a user error for KEY because git trees are read-only maps."
  (user-error "Cannot delete key %S from gitoxide-tree" key))

(gitoxide--define-seq gitoxide-tree
  gitoxide--tree-elt gitoxide--tree-length gitoxide--tree-copy)

;;;###autoload
(defun gitoxide-open (path)
  "Open the Git repository at PATH and return its `gitoxide-repository'."
  (gitoxide--repository-from-handle
   (gitoxide-core-open (expand-file-name path))))

;;;###autoload
(defun gitoxide-discover (directory)
  "Discover the Git repository at or above DIRECTORY."
  (gitoxide--repository-from-handle
   (gitoxide-core-discover (expand-file-name directory))))

(defun gitoxide-repository-refs (repository &optional prefix)
  "Return REPOSITORY's references as a `gitoxide-refs' sequence.
When PREFIX is non-nil, keep only names starting with it."
  (gitoxide--refs-from-handle
   repository
   (gitoxide-core-refs (gitoxide-repository--handle repository) prefix)))

(defun gitoxide-repository-rev-parse (repository spec)
  "Resolve REPOSITORY's revision specification SPEC to an object id."
  (gitoxide-core-rev-parse (gitoxide-repository--handle repository) spec))

(defun gitoxide-repository-commit (repository rev)
  "Return REPOSITORY's commit named by revision specification REV."
  (let* ((handle (gitoxide-repository--handle repository))
         (oid (gitoxide-core-rev-parse handle rev))
         (peeled (gitoxide-core-peel-commit handle oid)))
    (gitoxide--commit-from-oid repository peeled)))

(defun gitoxide-repository-tree (repository rev)
  "Return REPOSITORY's tree named by revision specification REV."
  (let* ((handle (gitoxide-repository--handle repository))
         (oid (gitoxide-core-rev-parse handle rev))
         (peeled (gitoxide-core-peel-tree handle oid)))
    (gitoxide--tree-from-oid repository peeled)))

(defun gitoxide-repository-blob (repository rev)
  "Return REPOSITORY's blob named by revision specification REV."
  (let* ((handle (gitoxide-repository--handle repository))
         (oid (gitoxide-core-rev-parse handle rev))
         (peeled (gitoxide-core-peel-blob handle oid)))
    (gitoxide--blob-from-oid repository peeled)))

(defun gitoxide-repository-tag (repository rev)
  "Return REPOSITORY's annotated tag named by revision specification REV."
  (let* ((handle (gitoxide-repository--handle repository))
         (oid (gitoxide-core-rev-parse handle rev))
         (kind (gitoxide-core-object-kind handle oid)))
    (unless (equal kind "tag")
      (user-error "Revision %s is not an annotated tag (object kind %s)"
                  rev kind))
    (gitoxide--tag-from-oid repository oid)))

(defun gitoxide-repository-object (repository rev)
  "Return REPOSITORY's object named by revision specification REV."
  (let* ((handle (gitoxide-repository--handle repository))
         (oid (gitoxide-core-rev-parse handle rev))
         (kind (gitoxide-core-object-kind handle oid)))
    (pcase kind
      ("commit" (gitoxide--commit-from-oid repository oid))
      ("tree" (gitoxide--tree-from-oid repository oid))
      ("blob" (gitoxide--blob-from-oid repository oid))
      ("tag" (gitoxide--tag-from-oid repository oid))
      (_ (error "Unsupported Git object kind: %S" kind)))))

(defun gitoxide-repository-head-commit (repository)
  "Return the commit at HEAD of REPOSITORY, or nil when HEAD is unborn."
  (when-let* ((oid (gitoxide-repository-head-id repository)))
    (gitoxide--commit-from-oid repository oid)))

(defun gitoxide-repository-log (repository &optional rev &rest options)
  "Return a lazy `gitoxide-revwalk' of commits in REPOSITORY.
REV is a revision specification and defaults to \"HEAD\".  OPTIONS is a
property list accepting :sort, one of `breadth-first' (the default),
`newest-first' or `oldest-first' (eager, materializes the history), and
:first-parent, a boolean."
  (let* ((handle (gitoxide-repository--handle repository))
         (oid (gitoxide-core-rev-parse handle (or rev "HEAD")))
         (tip (gitoxide-core-peel-commit handle oid))
         (sort (or (plist-get options :sort) 'breadth-first))
         (sort-name (if (symbolp sort) (symbol-name sort) sort))
         (first-parent (plist-get options :first-parent))
         (walk (gitoxide-core-revwalk handle tip sort-name first-parent)))
    (gitoxide--revwalk-from-handle repository walk)))

(defun gitoxide-commit-tree (commit)
  "Return COMMIT's tree as a `gitoxide-tree'."
  (gitoxide--tree-from-oid
   (gitoxide-commit--repository commit)
   (gitoxide-commit-tree-id commit)))

(defun gitoxide-commit-parents (commit)
  "Return COMMIT's parents as a list of `gitoxide-commit' objects."
  (let ((repository (gitoxide-commit--repository commit)))
    (mapcar (lambda (oid) (gitoxide--commit-from-oid repository oid))
            (gitoxide-commit-parent-ids commit))))

(defun gitoxide-tree-entry-object (entry)
  "Return the Git object ENTRY points to."
  (let ((repository (gitoxide-tree-entry--repository entry))
        (oid (gitoxide-tree-entry-id entry)))
    (pcase (gitoxide-tree-entry-kind entry)
      ("tree" (gitoxide--tree-from-oid repository oid))
      ("commit" (gitoxide--commit-from-oid repository oid))
      ((or "blob" "executable" "link") (gitoxide--blob-from-oid repository oid))
      (kind (error "Unsupported tree entry kind: %S" kind)))))

(defun gitoxide-tag-object (tag)
  "Return the Git object TAG points to."
  (let ((repository (gitoxide-tag--repository tag))
        (oid (gitoxide-tag-target-id tag)))
    (pcase (gitoxide-tag-target-kind tag)
      ("commit" (gitoxide--commit-from-oid repository oid))
      ("tree" (gitoxide--tree-from-oid repository oid))
      ("blob" (gitoxide--blob-from-oid repository oid))
      ("tag" (gitoxide--tag-from-oid repository oid))
      (kind (error "Unsupported tag target kind: %S" kind)))))

(defun gitoxide-blob-bytes (blob)
  "Return BLOB's content as a unibyte string."
  (gitoxide-core-blob-bytes (gitoxide-blob--handle blob)))

(defun gitoxide-blob-string (blob)
  "Return BLOB's content decoded as UTF-8."
  (decode-coding-string (gitoxide-blob-bytes blob) 'utf-8))

(provide 'gitoxide)
;;; gitoxide.el ends here
