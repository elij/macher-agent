;;; search_web.el --- Live web search and URL context server tool -*- lexical-binding: t; -*-

(setq macher-agent-search-web-tool
      (gptel-make-tool
       :name "search_web"
       :description "Search the live web and optionally inspect specific URLs via server-side Google Search and URL context."
       :category "server"
       :include nil
       :args '((:name "query"
                      :type "string"
                      :description "Search query or research question to answer with live web search and optional URL context.")
               (:name "urls"
                      :type "array"
                      :items (:type "string")
                      :optional t
                      :description "Optional list of specific URLs to read alongside live web search results."))
       :async t
       :function
       (macher-agent-make-server-tool-function
        '("google_search" "url_context")
        :prompt-fn
        (lambda (query &optional urls)
          (let* ((clean-query (if (stringp query) (string-trim query) ""))
                 (items (cond
                         ((stringp urls) (list urls))
                         ((vectorp urls) (append urls nil))
                         ((listp urls) urls)
                         (t nil)))
                 (clean-urls
                  (delq nil
                        (mapcar (lambda (u)
                                  (when (stringp u)
                                    (let ((s (string-trim u)))
                                      (unless (string-empty-p s) s))))
                                items))))
            (cond
             ((and (not (string-empty-p clean-query)) clean-urls)
              (format "%s\n\nURLs:\n%s"
                      clean-query
                      (mapconcat (lambda (u) (concat "- " u)) clean-urls "\n")))
             ((not (string-empty-p clean-query)) clean-query)
             (clean-urls
              (format "Inspect and summarise the following URLs:\n%s"
                      (mapconcat (lambda (u) (concat "- " u)) clean-urls "\n")))
             (t nil)))))))
