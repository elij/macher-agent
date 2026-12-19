;;; url_context.el --- Server-side URL context reader tool -*- lexical-binding: t; -*-

(setq macher-agent-url-context-tool
      (gptel-make-tool
       :name "url_context"
       :description "Fetch and inspect web pages directly via server-side URL context."
       :category "server"
       :include nil
       :args '((:name "urls"
                      :type "array"
                      :items (:type "string")
                      :description "List of URLs to fetch and inspect via server-side URL context.")
               (:name "query"
                      :type "string"
                      :optional t
                      :description "Optional question or extraction focus for the given URLs."))
       :async t
       :function
       (macher-agent-make-server-tool-function
        '("url_context")
        :prompt-fn
        (lambda (urls &optional query)
          (let* ((items (cond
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
                                items)))
                 (clean-query (if (stringp query) (string-trim query) "")))
            (when clean-urls
              (let ((url-block (mapconcat (lambda (u) (concat "- " u)) clean-urls "\n")))
                (if (string-empty-p clean-query)
                    (format "Inspect and summarise the following URLs:\n%s" url-block)
                  (format "%s\n\nURLs:\n%s" clean-query url-block)))))))))
