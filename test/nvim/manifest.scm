;; Neovim for the differential gate only (test/nvim/diff.clj): check.sh
;; runs it through guix shell -m when nvim is not on PATH, so nothing is
;; installed into a profile.
(specifications->manifest '("neovim"))
