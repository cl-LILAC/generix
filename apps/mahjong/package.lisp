(uiop:define-package #:generix.mahjong
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme #:generix.games)
  (:export #:mahjong-app #:open-mahjong #:mahjong-package-version
           #:mahjong-package-self-check #:free-tile-p #:matching-faces-p))
(in-package #:generix.mahjong)
