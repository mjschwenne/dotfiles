;;; langrules.el --- AUCTeX style for `langrules.sty'  -*- lexical-binding: t; -*-

;;; Commentary:

;; AUCTeX style for `packages/langrules.sty' (named inference rules for
;; programming languages, built on mathpartir).
;;
;; Its main job is to tell `texmathp' that rule premises and conclusions are
;; already typeset in math mode.  Without this, every cdlatex shortcut typed
;; inside a rule body gets wrapped in $...$, because `cdlatex-ensure-math'
;; consults `texmathp' and `texmathp' only knows the macros listed in
;; `texmathp-tex-commands'.
;;
;; Install this as <TeX-style-private>/langrules.el, which by default means
;; ~/.emacs.d/auctex/style/langrules.el.  It is then loaded automatically for
;; any document that does \usepackage{langrules}.
;;
;; Note: the style hook only runs if AUCTeX knows the document loads
;; langrules, which it learns by parsing.  For a master file without a
;; \documentclass -- such as this project's tr.tex, a wrapper that only does
;; \input{main} -- `TeX-tex-mode' guesses plain TeX, whose \input regexp
;; requires the space form (\input main), so the brace form is never
;; recorded.  Give such a wrapper a `% -*- mode: latex; -*-' cookie, reopen
;; it, then press C-c C-n once to regenerate auto/<master>.el.

;;; Code:

(require 'tex)
(require 'latex)
(require 'texmathp)

;; Silence the compiler:
(declare-function font-latex-add-keywords
                  "font-latex"
                  (keywords class))

(defvar LaTeX-langrules-label-locations '("lab" "left" "right")
  "Valid rule label positions for \\SetRuleLabelLoc and \\Rule.
These are passed through to mathpartir's \\infer*.")

(defvar LaTeX-langrules-define-wrappers
  '("DefineLocalRule" "DefineChorRule" "DefineRewriteRule" "DefineNtwkRule"
    "DefineKindingRule" "DefineLocalTypingRule" "DefineTypingRule"
    "DefineRuntimeRule" "DefineNtwkTypingRule" "DefineSysRule")
  "Project-level \\Define...Rule wrappers around \\DefineRule.
Each takes {display-name}{premises}{conclusion}.  These are defined in
macros.tex rather than in langrules.sty, but they are thin shims whose
arguments are math in exactly the same way, so they are handled here
instead of in a second style file.")

(TeX-add-style-hook
 "langrules"
 (lambda ()
   (TeX-run-style-hooks "etoolbox" "xparse" "mathpartir" "hyperref")

   ;; Macros from langrules.sty itself.
   (TeX-add-symbols
    ;; \ruleref*[label-name]{display-name}
    '("ruleref"  ["Label name"] "Display name")
    '("ruleref*" ["Label name"] "Display name")
    ;; \Rule*[location]{display-name}[label-name]{premises}{conclusion}
    ;; Premises and conclusion are left as empty groups rather than
    ;; minibuffer prompts: they are multi-line math, not one-line answers.
    '("Rule"
      [TeX-arg-completing-read ("lab" "left" "right") "Label location"]
      "Display name" ["Label name"] t nil)
    '("Rule*"
      [TeX-arg-completing-read ("lab" "left" "right") "Label location"]
      "Display name" ["Label name"] t nil)
    ;; \DefineRule[control-sequence]{display-name}[label-name]{premises}{conclusion}
    '("DefineRule"
      ["Control sequence"] "Display name" ["Label name"] t nil)
    '("SetRuleLabelLoc"
      (TeX-arg-completing-read ("lab" "left" "right") "Label location"))
    "SetRuleLabelVCenter"
    "UnsetRuleLabelVCenter")

   ;; The two toggles take no argument, so suppress the empty group that
   ;; `TeX-insert-braces' would otherwise append.
   (setq-local TeX-insert-braces-alist
               (append TeX-insert-braces-alist
                       '(("SetRuleLabelVCenter"   . nil)
                         ("UnsetRuleLabelVCenter" . nil))))

   ;; The project's \Define...Rule{name}{premises}{conclusion} wrappers.
   (apply #'TeX-add-symbols
          (mapcar (lambda (name) (list name "Rule name" t nil))
                  LaTeX-langrules-define-wrappers))

   (LaTeX-add-environments
    '("ruleset"  ["Width"])
    '("ruleset*" ["Width"]))

   ;; The point of this file: rule bodies are math mode.
   ;;
   ;; `arg-on' applies to every braced or bracketed argument of the macro,
   ;; not just the first -- `texmathp-match-macro' walks back out of nested
   ;; braces and over preceding sibling groups.  It also means the rule's
   ;; name argument counts as math, which is harmless here.
   ;;
   ;; The mathpar entries belong to mathpartir, for which AUCTeX ships no
   ;; style file; they are safe here because langrules.sty requires it.
   (dolist (entry (append
                   '(("\\Rule"                  arg-on)
                     ("\\DefineRule"            arg-on)
                     ("ruleset"                 env-on)
                     ("ruleset*"                env-on)
                     ("mathpar"                 env-on)
                     ("mathparpagebreakable"    env-on))
                   (mapcar (lambda (name) (list (concat "\\" name) 'arg-on))
                           LaTeX-langrules-define-wrappers)))
     (add-to-list 'texmathp-tex-commands entry))
   ;; `texmathp-tex-commands' is compiled into internal lists once, and
   ;; nothing recompiles it lazily, so this call is required.
   (texmathp-compile)

   ;; Rule definitions are routinely written with each argument on its own
   ;; line.  `texmathp-match-macro' otherwise only steps back over argument
   ;; groups that physically touch, and would not recognise those bodies.
   ;; It tolerates at most one newline between groups, so a blank line still
   ;; terminates the chain.
   (setq-local texmathp-allow-detached-args t)

   ;; Fontification
   (when (and (fboundp 'font-latex-add-keywords)
              (eq TeX-install-font-lock 'font-latex-setup))
     (font-latex-add-keywords '(("ruleref" "*[{"))
                              'reference)
     (font-latex-add-keywords (append
                               '(("Rule"       "*[{[{{")
                                 ("DefineRule" "[{[{{"))
                               (mapcar (lambda (name) (list name "{{{"))
                                       LaTeX-langrules-define-wrappers))
                              'function)))
 TeX-dialect)

(defvar LaTeX-langrules-package-options nil
  "Package options for the langrules package.")

;;; langrules.el ends here
