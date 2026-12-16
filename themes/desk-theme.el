;;; desk-theme.el --- a yellow-ish light theme -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; Author: Alexey Bochkarev <https://www.bochkarev.io>
;; Maintainer: Alexey Bochkarev <https://www.bochkarev.io>
;; Source: original
;;
;;; Commentary:
;;
;; A colorful light theme on warm, yellow "paper" backgrounds.
;; Originally based on doom-homage.
;;
;;; Code:

(require 'doom-themes)


;;
;;; Variables

(defgroup desk-theme nil
  "Options for the `desk' theme."
  :group 'doom-themes)

(defcustom desk-padded-modeline doom-themes-padded-modeline
  "If non-nil, add a 4px padding to the mode-line.
Can be an integer to determine the exact padding."
  :group 'desk-theme
  :type '(choice integer boolean))

;; Shared heading styles: org-level-N and the matching LaTeX sectioning faces
;; both inherit these, so each level is styled in one place (see the face list).
(defface desk-heading-1 '((t)) "Level-1 headings: org level 1, LaTeX \\section."
  :group 'desk-theme)
(defface desk-heading-2 '((t)) "Level-2 headings: org level 2, LaTeX \\subsection."
  :group 'desk-theme)
(defface desk-heading-3 '((t)) "Level-3 headings: org level 3, LaTeX \\subsubsection."
  :group 'desk-theme)


;;
;;; Theme definition

(def-doom-theme desk
  "A colorful light theme on yellow paper."

  ;; name        default   256       16
  ((bg         '("#FFFFF0" "#ffffee" "white"        ))
   (bg-alt     '("#FFFDD0" "#ffffd7" "white"        ))
   ;; Warm (yellow-tinted) greys, so that UI elements don't look dirty on cream
   (base0      '("#F5F2E0" "#eeeeee" "white"        ))
   (base1      '("#EDE9D3" "#e4e4e4" "brightblack"  ))
   (base2      '("#E3DFC5" "#dadada" "brightblack"  ))
   (base3      '("#CFCAB0" "#c6c6c6" "brightblack"  ))
   (base4      '("#87826B" "#878787" "brightblack"  ))
   (base5      '("#383a42" "#424242" "brightblack"  ))
   (base6      '("#202328" "#2e2e2e" "brightblack"  ))
   (base7      '("#1c1f24" "#1e1e1e" "brightblack"  ))
   (base8      '("#1b2229" "black"   "black"        ))
   (fg         '("#383a42" "#424242" "black"        ))
   (fg-alt     '("#87826B" "#878787" "brightblack"  ))
   (bg-accent  '("#FFBF00" "#ffaf00" "yellow"       ))
   (bg-accent-soft '("#FFE08A" "#ffd787" "yellow"   ))

   (grey       base4)
   (red        '("#C0392B" "#af0000" "red"          ))
   (orange     '("#C2410C" "#d75f00" "brightred"    ))
   (green      '("#006400" "#005f00" "green"        ))
   (teal       '("#00797F" "#008787" "brightgreen"  ))
   (yellow     '("#FAFA33" "#ffff5f" "yellow"       ))
   (yellow-alt '("#fafadd" "#ffffd7" "yellow"       ))
   (blue       '("#000080" "#000087" "brightblue"   ))
   (dark-blue  '("#030f64" "#00005f" "blue"         ))
   (light-blue '("#e8f4f8" "#eeeeee" "white"        ))
   (magenta    '("#a626a4" "#af00af" "magenta"      ))
   (violet     '("#9B3D9A" "#875f87" "brightmagenta"))
   (cyan       '("#0172A3" "#0087af" "brightcyan"   ))
   (dark-cyan  '("#005478" "#005f87" "cyan"         ))

   ;; face categories -- required for all themes
   (highlight      blue)
   (vertical-bar   (doom-darken base2 0.1))
   (selection      base3)
   (builtin        violet)
   (comments       green)
   (doc-comments   (doom-darken comments 0.15))
   (constants      cyan)
   (functions      blue)
   (keywords       blue)
   (methods        dark-cyan)
   (operators      fg)
   (type           dark-cyan)
   (strings        orange)
   (variables      fg)
   (numbers        red)
   (region         bg-accent-soft)
   (error          red)
   (warning        '("#A66A00" "#af8700" "yellow"))
   (success        green)
   (vc-modified    orange)
   (vc-added       green)
   (vc-deleted     red)

   ;; custom categories
   (-modeline-pad
    (when desk-padded-modeline
      (if (integerp desk-padded-modeline) desk-padded-modeline 4)))

   (modeline-fg     'unspecified)
   (modeline-fg-alt base4)

   (modeline-bg            (doom-darken bg-alt 0.1))
   (modeline-bg-l          modeline-bg)
   (modeline-bg-inactive   (doom-darken bg 0.1))
   (modeline-bg-inactive-l (doom-darken bg-alt 0.05)))


  ;;;; Base theme face overrides
  (;;;; font-lock / syntax: colors come from the categories above
   ((font-lock-builtin-face       &override) :weight 'bold)
   ((font-lock-constant-face      &override) :weight 'bold)
   ((font-lock-doc-face           &override) :slant 'italic)
   ((font-lock-function-name-face &override) :weight 'bold)
   ((font-lock-keyword-face       &override) :weight 'bold)
   ((font-lock-type-face          &override) :weight 'bold)

   ;;;; basic UI
   ((hl-line &override) :background (doom-blend bg-accent bg 0.12))
   (line-number :foreground (doom-lighten base4 0.25))
   (line-number-current-line :foreground base8 :background bg-accent :weight 'bold)
   (mode-line
    :background modeline-bg :foreground modeline-fg
    :box (if -modeline-pad `(:line-width ,-modeline-pad :color ,modeline-bg)))
   (mode-line-inactive
    :background modeline-bg-inactive :foreground modeline-fg-alt
    :box (if -modeline-pad `(:line-width ,-modeline-pad :color ,modeline-bg-inactive)))
   (mode-line-emphasis :foreground base8)
   ((secondary-selection &override) :background base0)
   ((tooltip &override) :background base1 :foreground fg)

   ;;;; centaur-tabs
   (centaur-tabs-unselected :background bg-alt :foreground base4)
   ;;;; css-mode <built-in> / scss-mode
   (css-proprietary-property :foreground orange)
   (css-property             :foreground green)
   (css-selector             :foreground blue)
   ;;;; diredfl
   (diredfl-flag-mark      :background bg-accent)
   (diredfl-flag-mark-line :inherit 'underline :weight 'bold)
   ;;;; doom-modeline
   (doom-modeline-bar :background modeline-bg)
   ;;;; ediff <built-in>
   (ediff-current-diff-A        :foreground red   :background (doom-lighten red 0.8))
   (ediff-current-diff-B        :foreground green :background (doom-lighten green 0.8))
   (ediff-current-diff-C        :foreground blue  :background (doom-lighten blue 0.8))
   (ediff-current-diff-Ancestor :foreground teal  :background (doom-lighten teal 0.8))
   ;;;; desk headings: shared by org-level-N and font-latex sectioning faces
   (desk-heading-1 :foreground fg :background light-blue :weight 'bold :extend t :inherit 'underline)
   (desk-heading-2 :foreground dark-cyan :weight 'bold :extend t)
   (desk-heading-3 :foreground magenta   :weight 'bold :extend t :slant 'italic)
   ;;;; font-latex (AUCTeX)
   (font-latex-sectioning-2-face :inherit 'desk-heading-1) ; \section
   (font-latex-sectioning-3-face :inherit 'desk-heading-2) ; \subsection
   (font-latex-sectioning-4-face :inherit 'desk-heading-3) ; \subsubsection
   ;;;; gnus / mu4e
   (gnus-cite-2         :foreground orange)
   (gnus-header-content :foreground green)
   (gnus-header-from    :foreground red)
   (gnus-header-name    :inherit 'underline)
   (gnus-signature      :foreground green)
   (mu4e-flagged-face          :background bg :foreground magenta :weight 'bold)
   (mu4e-header-highlight-face :background bg-accent :foreground dark-blue :weight 'bold)
   (mu4e-highlight-face        :background bg :weight 'bold)
   (mu4e-related-face          :foreground base4 :slant 'italic)
   (mu4e-unread-face           :foreground blue :inherit 'underline)
   ;;;; helm
   (helm-candidate-number :background blue :foreground bg)
   ;;;; highlight-indent-guides
   (highlight-indent-guides-character-face :foreground base2)
   ;;;; ivy / ivy-posframe / swiper
   ((ivy-minibuffer-match-face-1 &override) :foreground (doom-darken grey 0.5))
   (ivy-posframe :background base0)
   ((swiper-line-face    &override) :background (doom-lighten blue 0.7) :foreground fg)
   ((swiper-match-face-1 &override) :background fg :foreground bg)
   ;;;; lsp-mode
   (lsp-face-highlight-read    :background (doom-blend red bg 0.2))
   (lsp-face-highlight-textual :inherit 'lsp-face-highlight-read)
   (lsp-face-highlight-write   :inherit 'lsp-face-highlight-read)
   (lsp-ui-doc-background      :background base0)
   ;;;; magit
   ((magit-diff-hunk-heading           &override) :foreground base4 :background base0 :weight 'bold)
   ((magit-diff-hunk-heading-highlight &override) :foreground fg    :background base1 :weight 'bold)
   (magit-blame-heading          :foreground orange :background bg-alt)
   (magit-diff-removed           :foreground (doom-darken red 0.2) :background (doom-blend red bg 0.1))
   (magit-diff-removed-highlight :foreground red :background (doom-blend red bg 0.2) :weight 'bold)
   ;;;; markdown-mode
   ((markdown-code-face &override) :background base1)
   (markdown-header-face     :foreground red :weight 'bold)
   (markdown-markup-face     :foreground base5)
   (mmm-default-submode-face :background base1)
   ;;;; org <built-in>
   (org-code :background base8 :foreground bg-accent :weight 'bold
             :box `(:line-width -1 :color ,base5))
   (org-document-info-keyword :background yellow-alt :weight 'bold
                              :box `(:line-width -1 :color ,blue :style released-button))
   (org-document-title :foreground blue :weight 'bold)
   (org-level-1 :inherit 'desk-heading-1)
   (org-level-2 :inherit 'desk-heading-2)
   (org-level-3 :inherit 'desk-heading-3)
   (org-list-dt :foreground blue)
   ((org-meta-line &override) :foreground blue)
   (org-ref-cite-face :foreground warning)
   ;; Make unfinished cookie & todo keywords bright to grab attention
   ((org-todo &override) :foreground red :background yellow-alt)
   ;; Make tags and dates have a pretty box around them
   ((org-tag &override)  :foreground fg :background yellow-alt
    :box `(:line-width -1 :color ,base5 :style released-button))
   ((org-date &override) :foreground fg :background yellow-alt
    :box `(:line-width -1 :color ,base5 :style released-button))
   ;; Make drawers and special keywords (like SCHEDULED) very bleak
   ((org-special-keyword &override) :foreground base4)
   ((org-drawer          &override) :foreground base4 :background base0)
   ;; Make the ellipsis as bleak as possible and reset underline/boxing
   (org-ellipsis :underline nil :box nil :foreground fg :background 'unspecified)
   ;; Make blocks have a slightly different background
   ((org-block            &override) :background yellow-alt)
   ((org-block-begin-line &override) :foreground fg :slant 'italic :background (doom-blend yellow bg 0.35))
   ((org-block-end-line   &override) :foreground fg :slant 'italic :background (doom-blend yellow bg 0.35))
   ((org-quote &override) :background yellow-alt)
   ((org-table &override) :foreground fg)
   ;; Make "unimportant" things like distant deadlines and things scheduled for
   ;; today bleak.
   (org-scheduled                 :foreground fg)
   (org-scheduled-previously      :foreground base8)
   (org-scheduled-today           :foreground fg)
   (org-upcoming-deadline         :foreground base8)
   (org-upcoming-distant-deadline :foreground fg)
   ;;;; outline <built-in> (org-level-N inherit these)
   ((outline-1 &override) :foreground fg)
   ((outline-2 &override) :foreground dark-cyan)
   ((outline-3 &override) :foreground magenta)
   ((outline-4 &override) :foreground green)
   ((outline-5 &override) :foreground orange)
   ((outline-6 &override) :foreground blue)
   ((outline-7 &override) :foreground violet)
   ((outline-8 &override) :foreground teal)
   ;;;; solaire-mode
   (solaire-mode-line-face
    :inherit 'mode-line
    :background modeline-bg-l
    :box (if -modeline-pad `(:line-width ,-modeline-pad :color ,modeline-bg-l)))
   (solaire-mode-line-inactive-face
    :inherit 'mode-line-inactive
    :background modeline-bg-inactive-l
    :box (if -modeline-pad `(:line-width ,-modeline-pad :color ,modeline-bg-inactive-l)))
   ;;;; vertico
   (vertico-current :background bg-accent)
   ;;;; web-mode
   (web-mode-current-element-highlight-face :background dark-blue :foreground bg)
   (web-mode-html-attr-name-face :foreground blue)
   (web-mode-html-tag-face       :foreground magenta :weight 'bold)
   ;;;; wgrep <built-in>
   (wgrep-face :background base1))

  ;;;; Base theme variable overrides
  ())

;;; desk-theme.el ends here
