;;; dv.el --- Emacs package dependency visualizer  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Théo Bori

;; Author: Théo Bori <theobori@disroot.org>
;; Maintainer: Théo Bori <theobori@disroot.org>
;; Keywords: tools
;; URL: https://github.com/theobori/dv
;; Version: 1.0.0
;; Package-Requires: ((emacs "30.1"))

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; dv is an Emacs package for visualizing dependent ELisp files and required packages.
;;
;; This package is able to produce an image representing a graph
;; of dependencies using Graphviz.

;;; Code:

(require 'package)

(defgroup dv ()
  "Emacs package dependency visualizer"
  :group 'tools
  :group 'external
  :link '(url-link :tag "GitHub Repository" "https://github.com/theobori/dv"))

;;;; Constants

(defconst dv-node-colors '("black"
			   "white"
			   "red"
			   "green"
			   "blue"
			   "yellow"
			   "cyan"
			   "magenta"
			   "orange"
			   "gray"
			   "lightgray"
			   "darkgray"
			   "brown"
			   "purple"
			   "lightblue"
			   "lightgreen"
			   "pink"
			   "beige"
			   "salmon"
			   "violet")
  "Graph node main colors available for customizations")

(defconst dv-type-package 'package
  "Graph node type for package")

(defconst dv-type-filepath 'filepath
  "Graph node type for filepath")

(defconst dv-type-dirpath 'dirpath
  "Graph node type for dirpath")

(defconst dv-types (list dv-type-package dv-type-filepath dv-type-dirpath)
  "Graph node types available")

(defconst dv-elisp-text-file-extension "el"
  "ELisp text file extension")

(defconst dv-require-regexp "(\\s-*require\\s-*'\\(?1:[a-z-]*\\)\\s-*"
  "Regular expression for capturing `require' package name")

(defconst dv-use-package-regexp "(use-package\\s-*\\(?1:[a-z-]+\\)"
  "Regular expression for capturing `use-package' package name")

(defconst dv-load-regexp "(load\\s-*\"\\(?1:.*\\)\""
  "Regular expression for capturing `load' file path")

(defconst dv-load-file-regexp "(load-file\\s-*\"\\(?1:.*\\)\"\\s-*)"
  "Regular expression for capturing `load-file' file path")

(defconst dv-package-match-pairs (list
				  (cons dv-require-regexp 1)
				  (cons dv-use-package-regexp 1))
  "List of cons, regular expressions that capture package names associated
with the amount of regexp groups for each")

(defconst dv-filepath-match-pairs (list
				   (cons dv-load-file-regexp 1)
				   (cons dv-load-regexp 1))
  "List of cons, regular expressions that capture package names associated
with the amount of regexp groups for each")

;;;; User options

(defcustom dv-dot-executable (executable-find "dot")
  "Dot executable"
  :type 'string
  :group 'dv)

(defcustom dv-node-properties `((,dv-type-package :color "red")
				(,dv-type-filepath :color "blue")
				(,dv-type-dirpath :color "green"))
  "Node properties"
  :type `(alist
          :value-type (plist :keys
			     (:color (choice (mapcar
					      (lambda (color) `(const :tag ,color ,color))
					      dv-node-colors)))))
  :group 'dv)

(defcustom dv-dot-extra-args nil
  "Dot executable extra arguments"
  :type '(repeat string)
  :group 'dv)

;;;; Structures

(cl-defstruct dv-graph-key "Representing a graph key"
	      (type dv-type-package
		    :read-only t
		    :type symbol
		    :documentation "Indicating the node type")
	      (label nil
		     :read-only t
		     :type string
		     :documentation "Representing the node label that will be used for producing the dot code"))

(cl-defstruct dv-graph-value "Representing a graph value"
	      (metadata nil
			:read-only t
			:type any
			:documentation "Representing the node metadata")
	      (children nil
			:read-only nil
			:type list
			:documentation "Containing the node children"))

;;;; Functions and Emacs user commands

(defun dv--get-string-from-file (filepath)
  "Return file FILEPATH content as string."
  (with-temp-buffer
    (insert-file-contents filepath)
    (buffer-string)))

(defun dv--match-strings-all-groups (regexp string groups-amount)
  "Returns a list of string where each string correspond to a REGEXP group
that matched text in STRING. GROUPS-AMOUNT is the amount of group within
REGEXP, each of them should be go from 1 to GROUPS-AMOUNT incrementing
by 1 each time."
  (save-match-data
    (let ((index 0)
	  (cycle-table (make-hash-table :test #'equal))
	  (matches))
      (while (and (string-match regexp string index)
		  (null (gethash index cycle-table)))
	(puthash index t cycle-table)
	(setq index (match-end 0))
	(let ((amount groups-amount))
	  (while (>= amount 1)
	    (let ((match (match-string-no-properties amount string)))
	      (when match
		(setq matches (cons match matches))))
	    (setq amount (- amount 1)))))
      matches)))

(defun dv--match-pairs (pairs string)
  "Returns a list of every pair, representing element of PAIRS, that
matched string."
  (let ((matches))
    (dolist (pair pairs)
      (let* ((regexp (car pair))
	     (groups-amount (cdr pair))
	     (other-matches (dv--match-strings-all-groups regexp string groups-amount)))
	(setq matches (append matches other-matches))))
    matches))

(defun dv--match-package-pairs (string)
  "Return packages name matched in STRING."
  (dv--match-pairs dv-package-match-pairs string))

(defun dv--match-filepath-pairs (string)
  "Return filepaths name matched in STRING."
  (dv--match-pairs dv-filepath-match-pairs string))

(defun dv--unique (seq)
  "Returns a copy of SEQ without duplicates. Wrapping
`cl-delete-duplicates'."
  (cl-remove-duplicates seq :test #'equal))

(defun dv-run-dot (dot-code sentinel &rest args)
  "It will create a dot subprocess by using `make-process', passing the
DOT-CODE code as standard input and using ARGS as CLI arguments. The
SENTINEL argument is supposed to be a function passed to the `:sentinel'
`make-process' property."
  (unless dv-dot-executable
    (error "Missing the dot executable"))
  (let ((process (make-process :name dv-dot-executable
                               :buffer nil
                               :command (append (list dv-dot-executable) args dv-dot-extra-args)
                               :connection-type 'pipe
			       :sentinel sentinel)))
    (process-send-string process dot-code)
    (process-send-eof process)))

(defmacro dv--make-create-graph-func (name process-element-func)
  `(defun ,name (&rest seq)
     (let ((graph (make-hash-table :test #'equal))
	   (seen (make-hash-table :test #'equal)))
       (dolist (element seq)
	 (,process-element-func graph seen element))
       graph)))

(defun dv--get-package-desc (pkg)
  "Returns `package-desc' object if PKG is available. Otherwise it returns
nil."
  (or
   (if (package-desc-p pkg) pkg)
   (cadr (assq pkg package-alist))
   (let ((built-in (assq pkg package--builtins)))
     (if built-in
         (package--from-builtin built-in)
       (cadr (assq pkg package-archive-contents))))
   ;; If the package was not in cache,
   ;; we can try to install it using `package-install'
   ;;
   ;; And then we should be able to get it from cache by calling the
   ;; `dv--get-package-desc' function again
   (unless (package-installed-p pkg)
     ;; Can signal an error
     (package-install pkg)
     (dv--get-package-desc pkg))))

(defun dv-get-package-desc (pkg)
  "Wrapping `dv--get-package-desc'."
  (unless package--initialized
    (package-initialize t))
  (dv--get-package-desc pkg))

(defun dv--get-package-graph-key (pkg)
  "Returns a `dv-graph-key' with PKG which can be a string or a symbol."
  (make-dv-graph-key
   :type dv-type-package
   :label (cond ((symbolp pkg) (symbol-name pkg))
		((stringp pkg) pkg)
		(t (error "Invalid label type %s" (type-of pkg))))))

(defun dv--package-update-graph (graph seen pkg &optional parent-value)
  "Fill GRAPH, which is a hash table, with a PKG metadata and its
dependencies. The packages metadatas are retrieved thanks to the
`dv--get-package-desc' function. It returns GRAPH."
  (when pkg
    (let ((key (dv--get-package-graph-key pkg)))
      (when parent-value
	(setf (dv-graph-value-children parent-value)
	      (cons key (dv-graph-value-children parent-value))))
      (unless (gethash key seen)
	(puthash key t seen)
	(let* ((desc (dv-get-package-desc pkg))
	       (value (make-dv-graph-value :metadata desc)))
	  ;; Process PKG reqs
	  (dolist (req (package-desc-reqs desc))
	    (let ((child (car req)))
	      (dv--package-update-graph graph seen child value)))
	  (puthash key value graph)))))
  graph)

(dv--make-create-graph-func dv-package-create-graph dv--package-update-graph)

(defun dv--get-absolute-filepath (filepath &optional basedir)
  "Returns an absolute FILEPATH"
  (or
   (when (file-name-absolute-p filepath) filepath)
   (when basedir (expand-file-name
		  (file-name-concat basedir filepath)))
   (expand-file-name filepath)))

(defun dv--filepath-update-graph (graph seen filepath &optional parent-value basedir)
  "Fill GRAPH, which is a hash table depending of the text found in the
content read from FILEPATH. It returns GRAPH.

So, FILEPATH will be read, then parsed to extract dependencies. Basically,
we are looking for ELisp expression with keywords like `require',
`use-package', `load-path', etc.."
  (let* ((absolute-path (dv--get-absolute-filepath filepath basedir))
	 (key (make-dv-graph-key :type dv-type-filepath
				 :label absolute-path)))
    (when parent-value
      (setf (dv-graph-value-children parent-value)
	    (cons key (dv-graph-value-children parent-value))))
    (unless (gethash key seen)
      (puthash key t seen)
      ;; Read file text and match dependencies
      (let* ((text (dv--get-string-from-file absolute-path))
	     (c-packages (dv--unique (dv--match-package-pairs text)))
	     (c-filepaths (dv--unique (dv--match-filepath-pairs text)))
	     (next-basedir (file-name-directory (expand-file-name absolute-path)))
	     (value (make-dv-graph-value :metadata absolute-path)))
	;; Process package dependencies
	(dolist (c-package c-packages)
	  (dv--package-update-graph graph seen (intern c-package) value))
	;; Process filepath dependencies
	(dolist (c-filepath c-filepaths)
	  (dv--filepath-update-graph graph seen c-filepath value next-basedir))
	(puthash key value graph))))
  graph)

(dv--make-create-graph-func dv-filepath-create-graph dv--filepath-update-graph)

;; This function cannot have a parent node at the moment
(defun dv--dirpath-update-graph (graph seen dir)
  "Recursively find ELisp text files (.el files) and process them."
  (let* ((absolute-path (expand-file-name dir))
	 (key (make-dv-graph-key :type dv-type-dirpath
				 :label absolute-path)))
    (unless (gethash key seen)
      (puthash key t seen)
      (let* ((value (make-dv-graph-value :metadata absolute-path))
	     (regexp (concat "\\." dv-elisp-text-file-extension "$"))
	     (c-filepaths (directory-files-recursively absolute-path regexp)))
	(dolist (c-filepath c-filepaths)
	  (dv--filepath-update-graph graph seen c-filepath value))
	(puthash key value graph))))
  graph)

(dv--make-create-graph-func dv-dirpath-create-graph dv--dirpath-update-graph)

(defun dv--create-dot-code-links (graph)
  "Returns a string representing dot code dependencies relations for a
directed GRAPH. CELL represents a GRAPH value containing the needed
metadatas to traverse the GRAPH."
  (let ((keys (hash-table-keys graph))
	(dot-links))
    (dolist (key keys)
      (let* ((label (dv-graph-key-label key))
	     (value (gethash key graph))
	     (children (dv-graph-value-children value)))
	(dolist (child-key children)
	  (push (concat "\"" label "\" -> \""
			(dv-graph-key-label child-key) "\"")
		dot-links))))
    (string-join dot-links "\n")))

(defun dv--get-node-color (key-type)
  (let ((color (plist-get
		(alist-get key-type dv-node-properties) :color)))
    (unless color
      (error "Unable to fetch node color with type %s" key-type))
    color))

(defun dv--get-key-color (key)
  (dv--get-node-color (dv-graph-key-type key)))

(defun dv--create-dot-code-var-declarations (graph)
  "Helper function that produce node declarations for every node of the
GRAPH. It's mainly for prenventing orphan nodes."
  (let ((keys (hash-table-keys graph))
	(f (lambda (key)
	     (let ((label (dv-graph-key-label key))
		   (color (dv--get-key-color key)))
	       (concat "\"" label "\"" "[color=" color "]")))))
    (string-join (mapcar f keys) "\n")))

(defun dv-create-dot-code (graph &optional dest-file)
  "It returns a string representing a directed GRAPH in the dot language
with. KEYS are the root nodes that will be traversed in depth. DEST-FILE
is an optional parameter, if non-nil it should specify a filepath with
the produced dot code will be written."
  (let ((dot-code (string-join
		   (list
		    "digraph {"
		    ;; Preventing a scenario where there are only orphans nodes,
		    ;; resulting into a blank graph
		    ;;
		    ;; So we first declare every dependency as a header
		    (dv--create-dot-code-var-declarations graph)
		    ;; Then we compute the nodes links
		    (dv--create-dot-code-links graph)
		    "}")
		   "\n")))
    (when dest-file
      (with-temp-file dest-file
	(insert dot-code)))
    dot-code))

(defun dv--process (graph dest-file &optional open-file)
  "It produces dot code representing KEYS dependencies. This dot
code is passed to the dot program that will interpret it, then create an
image written at the DEST-FILE filepath. If OPEN-FILE is non-nil, the
produced image will be open by Emacs when possible."
  (let* ((dot-code (apply #'dv-create-dot-code graph nil))
	 (file-format (file-name-extension dest-file))
	 (absolute-path (expand-file-name dest-file))
	 ;; Sentinel function evaluated after the dot process execution.
	 ;; It has access to OPEN-FILE and DEST-FILE.
	 (sentinel (lambda (proc _)
		     (let ((status (process-exit-status proc)))
		       (unless (equal status 0)
			 (error "%s failed with status code %s" proc status)))
		     (message "The file %s has been created" absolute-path)
		     (when (and (display-graphic-p) open-file)
		       (find-file absolute-path)))))
    (dv-run-dot dot-code sentinel "-T" file-format "-o" dest-file)))

(defun dv--read-package ()
  "Function taken and adapted from the `describe-package' source code."
  (let* ((guess (or (function-called-at-point)
                    (symbol-at-point))))
    (require 'finder-inf nil t)
    ;; Load the package list if necessary (but don't activate them).
    (unless package--initialized
      (package-initialize t))
    (let ((packages (append (mapcar #'car package-alist)
                            (mapcar #'car package-archive-contents)
                            (mapcar #'car package--builtins))))
      (unless (memq guess packages)
        (setq guess nil))
      (setq packages (mapcar #'symbol-name packages))
      (let ((val
             (completing-read (format-prompt "Select package" guess)
                              packages nil t nil nil (when guess
                                                       (symbol-name guess)))))
        (intern val)))))

(defun dv--read-path (func &rest args)
  "Generic wrapper for functions that returns a path that must be absolute."
  (expand-file-name (apply func args)))

(defun dv--read-file (&rest args)
  "`read-file-name' wrapper that return an absolute path."
  (apply #'dv--read-path #'read-file-name args))

(defun dv--read-directory (&rest args)
  "`read-directory-name' wrapper that return an absolute path."
  (apply #'dv--read-path #'read-directory-name args))

(defmacro dv--make-entry-point-func (name create-graph-func read-dep-func)
  `(defun ,name (dest-file &optional open-file &rest seq)
     "It generates an image file representing dependencies with a graph. See
`dv--process' for more details."
     (interactive (nreverse (list
			     (funcall ,read-dep-func)
			     t
			     (dv--read-file "Destination file: "))))
     (dv--process (apply ,create-graph-func seq)
		  dest-file open-file)))

(dv--make-entry-point-func dv-package #'dv-package-create-graph #'dv--read-package)
(dv--make-entry-point-func dv-filepath #'dv-filepath-create-graph
			   (lambda () (dv--read-file "Read File: " nil nil t)))
(dv--make-entry-point-func dv-dirpath #'dv-dirpath-create-graph
			   (lambda () (dv--read-directory "Read directory: " nil nil t)))
(provide 'dv)

;;; dv.el ends here
