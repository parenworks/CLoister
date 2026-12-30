;;;; web/package.lisp - Web admin panel for CLoister

(defpackage #:cloister.web
  (:use #:cl)
  (:import-from #:cloister
                #:*state-lock* #:*sessions* #:*server-bans* #:*admins* #:*listening*
                #:*recent-events* #:*login-required* #:nick= #:log-event
                #:find-account #:check-password #:admin-name-p
                #:record-failed-login #:recent-failures #:*max-failed-logins*
                #:list-people #:list-channels #:list-accounts
                #:kill-session #:ban-address #:unban-address
                #:create-account #:change-password #:remove-account)
  (:local-nicknames (#:comp #:fluxion.components)
                    (#:events #:fluxion.events)
                    (#:server #:fluxion.server)
                    (#:cells #:fluxion.cells)
                    (#:render #:fluxion.render)
                    (#:bt #:bordeaux-threads)
                    (#:alex #:alexandria))
  (:export #:start-panel #:stop-panel))
