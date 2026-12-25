;;; org-unicode-print.eld --- data for org-unicode-print.el  -*- mode: lisp-data -*-
;;
;; Plain data, read with `read' (never evaluated).
;;
;; symbols : TeX command (without the backslash) -> Unicode text.
;;           Only what `org-entities' lacks or gets wrong for math;
;;           \alpha, \le, \in, \sum, ... already come from Org itself.
;; sub/sup : character -> Unicode sub/superscript glyph.  A script whose
;;           characters are all listed here is converted; otherwise it
;;           degrades to x_(ab) / x^(|A|).

((symbols
  ("mathbb{R}" . "ℝ") ("mathbb{N}" . "ℕ") ("mathbb{Z}" . "ℤ")
  ("mathbb{Q}" . "ℚ") ("mathbb{C}" . "ℂ") ("mathbb{E}" . "𝔼")
  ("mathbb{P}" . "ℙ")
  ("dots" . "…") ("ldots" . "…") ("cdots" . "⋯")
  ("to" . "→") ("mapsto" . "↦") ("vert" . "|") ("mid" . "∣")
  ("setminus" . "∖") ("leq" . "≤") ("geq" . "≥") ("neq" . "≠")
  ("approx" . "≈") ("top" . "ᵀ")
  ("min" . "min") ("max" . "max") ("lim" . "lim") ("log" . "log")
  ("exp" . "exp") ("argmin" . "argmin") ("argmax" . "argmax")
  ("quad" . "  ") ("," . " ") (";" . " ") ("!" . ""))

 (sub
  ("0" . "₀") ("1" . "₁") ("2" . "₂") ("3" . "₃") ("4" . "₄")
  ("5" . "₅") ("6" . "₆") ("7" . "₇") ("8" . "₈") ("9" . "₉")
  ("+" . "₊") ("-" . "₋") ("=" . "₌") ("(" . "₍") (")" . "₎")
  ("a" . "ₐ") ("e" . "ₑ") ("h" . "ₕ") ("i" . "ᵢ") ("j" . "ⱼ")
  ("k" . "ₖ") ("l" . "ₗ") ("m" . "ₘ") ("n" . "ₙ") ("o" . "ₒ")
  ("p" . "ₚ") ("r" . "ᵣ") ("s" . "ₛ") ("t" . "ₜ") ("u" . "ᵤ")
  ("v" . "ᵥ") ("x" . "ₓ"))

 (sup
  ("0" . "⁰") ("1" . "¹") ("2" . "²") ("3" . "³") ("4" . "⁴")
  ("5" . "⁵") ("6" . "⁶") ("7" . "⁷") ("8" . "⁸") ("9" . "⁹")
  ("+" . "⁺") ("-" . "⁻") ("=" . "⁼") ("(" . "⁽") (")" . "⁾")
  ("a" . "ᵃ") ("b" . "ᵇ") ("c" . "ᶜ") ("d" . "ᵈ") ("e" . "ᵉ")
  ("f" . "ᶠ") ("g" . "ᵍ") ("h" . "ʰ") ("i" . "ⁱ") ("j" . "ʲ")
  ("k" . "ᵏ") ("l" . "ˡ") ("m" . "ᵐ") ("n" . "ⁿ") ("o" . "ᵒ")
  ("p" . "ᵖ") ("r" . "ʳ") ("s" . "ˢ") ("t" . "ᵗ") ("u" . "ᵘ")
  ("v" . "ᵛ") ("w" . "ʷ") ("x" . "ˣ") ("y" . "ʸ") ("z" . "ᶻ")
  ("T" . "ᵀ") ("*" . "*") ("′" . "′")))
