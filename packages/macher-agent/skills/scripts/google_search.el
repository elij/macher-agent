;;; google_search.el --- Live Google Search server tool -*- lexical-binding: t; -*-

(setq macher-agent-google-search-tool
      (gptel-make-tool
       :name "google_search"
       :description "Ground answers in live web results via server-side Google Search."
       :category "server"
       :include nil
       :args (macher-agent-make-server-tool-args)
       :async t
       :function (macher-agent-make-server-tool-function '("google_search"))))
