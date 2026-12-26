;; Batch export org-mode files to RST for Sphinx
;; Usage: emacs --batch -l docs/export.el

(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(package-initialize)

(unless (package-installed-p 'ox-rst)
  (package-refresh-contents)
  (package-install 'ox-rst))

(require 'ox-rst)
(require 'ox-publish)

;; ox-rst 2025-04 needs org-element-type-p (Org 9.7+). Ubuntu emacs-nox is 29/9.6.
(require 'org-element)
(unless (fboundp 'org-element-type-p)
  (defun org-element-type-p (node types)
    (memq (org-element-type node)
          (if (listp types) types (list types)))))

;; ox-rst also calls org-element-parent, added in Org 9.7.
(unless (fboundp 'org-element-parent)
  (defun org-element-parent (node)
    (org-element-property :parent node)))

;; Org 9.7 renamed org-element-extract-element to org-element-extract.
(unless (fboundp 'org-element-extract)
  (defalias 'org-element-extract 'org-element-extract-element))

(unless (fboundp 'org-element-begin)
  (defun org-element-begin (node)
    (org-element-property :begin node)))

(unless (fboundp 'org-element-parent-element)
  (defun org-element-parent-element (node)
    (let ((parent (org-element-parent node)))
      (while (and parent
                  (not (org-element-type-p parent org-element-all-elements)))
        (setq parent (org-element-parent parent)))
      parent)))

;; ox-rst calls (org-element-lineage node 'table). Org 9.6 accepts a list only.
(defun capnp-fortran--lineage-types (orig datum &optional types with-self)
  (when (and types (symbolp types))
    (setq types (list types)))
  (funcall orig datum types with-self))
(advice-remove 'org-element-lineage #'capnp-fortran--lineage-types)
(advice-add 'org-element-lineage :around #'capnp-fortran--lineage-types)

;; Prefer Sphinx-friendly RST (no auto section numbers; titles from #+title)
(setq org-export-with-section-numbers nil)
(setq org-export-with-toc nil)
(setq org-export-with-author nil)
(setq org-export-with-timestamps nil)
(setq org-rst-headline-underline ?-)

(setq org-publish-project-alist
      '(("capnp-fortran-rst"
         :base-directory "./docs/orgmode/"
         :base-extension "org"
         :publishing-directory "./docs/source/"
         :publishing-function org-rst-publish-to-rst
         :recursive t
         :headline-levels 4
         :with-toc nil
         :section-numbers nil
         :with-author nil)))

(org-publish "capnp-fortran-rst" t)
