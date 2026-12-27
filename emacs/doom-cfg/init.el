;;; init.el -*- lexical-binding: t; -*-

(doom! :input

       :completion
       corfu
       vertico

       :ui
       deft
       doom
       hl-todo
       modeline
       workspaces

       :editor
       (evil +everywhere)
       file-templates
       fold
       (format +onsave)
       multiple-cursors
       parinfer
       rotate-text
       word-wrap

       :emacs
       dired
       electric
       ibuffer
       undo
       vc

       :term

       :checkers
       syntax

       :tools
       direnv
       editorconfig
       (eval +overlay)
       lookup
       magit
       terraform

       :os
       (:if IS-MAC macos)

       :lang
       cc
       clojure
       data
       dhall
       elixir
       emacs-lisp
       go
       haskell
       javascript
       json
       latex
       lua
       markdown
       nix
       (org +roam2)
       python
       rest
       rust
       sh
       web
       yaml

       :email
       notmuch

       :app
       everywhere

       :config
       (default +bindings +smartparens))

(setq doom-leader-key ","
      doom-leader-alt-key "C-,"
      doom-localleader-key ", m"
      doom-localleader-alt-key "C-, m")
