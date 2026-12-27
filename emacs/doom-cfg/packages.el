;; -*- no-byte-compile: t; -*-
;;; $DOOMDIR/packages.el

(package! auto-dim-other-buffers)
(package! citeproc)
(package! git-gutter)
(package! jinx :built-in t)
(package! org-appear)
(package! org-fancy-priorities)
;; Workaround for [1], as suggested in [2].
;; [1] https://github.com/integral-dw/org-superstar-mode/issues/63
;; [2] https://github.com/integral-dw/org-superstar-mode/issues/63#issuecomment-3671354248
(package! org-superstar :pin "17e248c6eb947ec00bd39c4f8311b15739cbcf8f")
(package! protobuf-mode)
(package! solaire-mode :disable t)
(package! vim-empty-lines-mode)
(package! ztree)
