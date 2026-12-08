(package! benchmark-init)

(unpin! gptel)

(package! shell-maker)
(package! acp)
(package! agent-shell)

(package! vui
  :recipe (:host github :repo "d12frosted/vui.el"))

(package! agent-ui
  :recipe (:host github :repo "smyrgeorge/agent-ui"
           :files (:defaults "bin" "skills" "assets")))

(package! agent-shell-hq
  :recipe (:host github :repo "SreenivasVRao/agent-shell-hq"))

(package! agent-shell-attention
  :recipe (:host github :repo "ultronozm/agent-shell-attention.el"))

(package! agent-recall
  :recipe (:host github :repo "Marx-A00/agent-recall"
           :files (:defaults "icons")))

(package! org-roam-ui)

(package! verb)

(package! windresize)

(package! expreg)

(package! sops
  :recipe (:host github :repo "djgoku/sops"))

(package! consult-compile-multi) ; consult frontend
(package! compile-multi-embark) ; embark actions
(package! compile-multi-nerd-icons) ; target icons
(package! projection-multi) ; project-aware dynamic targets

(package! lorem-ipsum) ;; fill paragraphs with lorem ipsum
