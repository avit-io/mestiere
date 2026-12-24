;;; mestiere.el --- What stands between an agent and who looks at it  -*- lexical-binding: t; -*-

;; Author: avit-io
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (sinopia "0.1.0"))
;; URL: https://github.com/avit-io/mestiere

;;; Commentary:
;; The door of the package: it requires the parts, so that (require 'mestiere) is enough.
;;
;; `mestiere-source'   the interface: a source is a value, and `mestiere-after' says what it is
;;                     after what happens, and what is to be done
;; `mestiere-events'   what a garzone tells, and how it is after
;; `mestiere-acp'      an agent that speaks the Agent Client Protocol
;; `mestiere-hooks'    an agent in its terminal, with hooks in the style of Claude Code
;; `mestiere-loop'     a model, with `mestiere-harness': its prompt, its tools, its leave
;;
;; `mestiere-contract' is not required: it is for who tries a source of their own.

;;; Code:

(require 'mestiere-events)
(require 'mestiere-source)
(require 'mestiere-acp)
(require 'mestiere-hooks)
(require 'mestiere-loop)
(require 'mestiere-harness)

(provide 'mestiere)
;;; mestiere.el ends here
