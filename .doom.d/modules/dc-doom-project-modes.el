;;; dc-doom-project-modes.el --- Configure usages of `def-project-mode!' from Doom Emacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2025  David Conner

;; Author: David Conner
;; Version: 0.0.1
;; Package-Requires: ((emacs "30.1") (doom "3.0.0-pre"))
;; Keywords: lisp

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary: This is me mostly remembering deeply engrained mys-information
;;; and eventually remembering "hey lsp-mode.el" actually has a mechanism
;;; preventing projects from evaluating LSP functions unless they're
;;; explicitly marked as safe... but the amount of time i spent screwing with
;;; stuff like this (never quite getting code to evaluate to clearly
;;; experience the UI/UX means that the incorrect dys-memories vastly
;;; outnumber the correct facts/information....... it's like literally a
;;; poisoned ML dataset.

;;; Code:

;; TODO: direnv project modes: figure out how to store a list of paths....

;; doomlisp -- "(dc-doom-project-modes-safelsp-tmp-add-nix \"$PWD\")"
;; doomlisp -- "(dc-doom-project-modes-safelsp-tmp-add-nix \"/data/ecto/nixos/cachix/devenv\")"

(defun dc-doom-project-modes-safelsp-tmp-add-nix (path)
  "Create or redefine a `def-project-mode!' to allow #'lsp to evaluate
automatically. `.dir-locals.el' wags a finger at you when you
`add-hook'. i.e. it requires evaluation, which is an annoying warning."
  (let ((nixpath
         (rx-let ((rxpath (literal path)))
           (rx bos rxpath "/" (* any) ".nix" eos))))
    (dc/notifi :body (format "Adding to +df-safelsp-nixtmp-mode: %s" nixpath))
    (def-project-mode! +df-safelsp-nixtmp-mode
      :match nixpath
      :add-hooks (list #'lsp)
      :modes '(nix-mode nix-ts-mode))))

(defun dc-doom-project-modes-safelsp-tmp-hint-nix (path)
  "Hint an expression to eval to add a doom project
mode. `def-project-mode!' is probably a wild-ass macro."
  (let ((nixpath
         (rx-let ((rxpath (literal path)))
           (rx bos rxpath "/" (* any) ".nix" eos))))
    (pp '(def-project-mode! +df-safelsp-nixtmp-mode
           :match nixpath
           :add-hooks (list #'lsp)
           :modes '(nix-mode nix-ts-mode)))))

(defun dc-doom-project-modes-safelsp-def-nix ()
  (let*
      ((rxnixprojects
        (rx bos (or "/data/dev/frc/nixos"
                    ;; "/data/ecto/x.files/.*/dotfiles"
                    "/data/ecto/nixos/cachix/devenv"
                    "/data/ecto/nixos/cachix/secretspec")
            "/" (* any) ".nix" eos)))
    (def-project-mode! +df-safelsp-nix-mode          
      :match rxnixprojects
      :add-hooks (list #'lsp)                      
      :modes '(nix-mode nix-ts-mode))))

;; ... dammit. idk how to use rx-let-eval
;; 
;; (let*
;;     ((nixprojects '(
;;                     "/data/dev/frc/nixos"
;;                     "/data/ecto/nixos/cachix/devenv"
;;                     "/data/ecto/nixos/cachix/secretspec"))
;;      (nixpath
;;       ;; (rx-let ((rxpaths (literal nixprojects)
;;       ;;                   ;; (mapcar (lambda (p) (literal p)) nixprojects)
;;       ;;                   )
;;       ;;          (rxpathsor (or rxpaths)))
;;       ;;   (rx bos rxpathsor "/" (* any) ".nix" eos))
;;       (rx-let ((rxpaths nixprojects))
;;         (rx bos (or nixprojects) "/" (* any) ".nix" eos)))))
;; (def-project-mode! +df-safelsp-nixtmp-mode
;;   :match 
;;   :add-hooks (list #'lsp)
;;   :modes '(nix-mode nix-ts-mode))

(provide 'dc-doom-project-modes)
;;; dc-doom-project-modes.el ends here

