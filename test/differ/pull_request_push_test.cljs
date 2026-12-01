;; Async, so it can't share pull-request-test's binding fixture.
(ns differ.pull-request-push-test
  (:require [clojure.test :refer [deftest is use-fixtures async]]
            ["child_process" :as cp]
            ["fs" :as fs]
            ["path" :as path]
            [differ.github-oauth :as github-oauth]
            [differ.pull-request :as pr]
            [differ.test-helpers :as helpers]))

(use-fixtures :each {:before (fn [] nil) :after (fn [] nil)})

(defn- git [dir & args]
  (.trim (cp/execFileSync "git" (clj->js args) #js {:cwd dir :encoding "utf8"})))

;; The caller owns repo-path, so anything git runs from it (hooks, config
;; commands) must never see the token.
(deftest push-with-token-never-runs-the-callers-hooks-test
  (async done
         (let [{repo :path cleanup :cleanup} (helpers/create-test-repo)
               remote (helpers/create-temp-dir "differ-remote")
               leaked (path/join remote "leaked")
               hook (path/join repo ".git" "hooks" "pre-push")]
           (git remote "init" "-q" "--bare")
           (fs/writeFileSync hook (str "#!/bin/sh\nenv > " leaked "\n"))
           (fs/chmodSync hook "755")
           (-> (pr/push-with-token! repo "main" remote "secret-token")
               (.then (fn [result]
                        (is (:success result) (:error result))
                        (is (= (git repo "rev-parse" "main") (git remote "rev-parse" "main")))
                        (is (not (fs/existsSync leaked)))))
               (.finally (fn []
                           (cleanup)
                           (helpers/remove-dir remote)
                           (done)))))))

(deftest push-branch-sends-identity-pushes-to-the-identitys-repo-test
  (async done
         (let [captured (atom nil)]
           (-> (with-redefs [github-oauth/configured-identity (constantly {:repos ["*"] :token "tok"})
                             pr/push-with-token! (fn [& args]
                                                   (reset! captured args)
                                                   (js/Promise.resolve {:success true}))]
                 (pr/push-branch! "/some/repo" "feature" "EquiStamp" "backoffice"))
               (.then (fn [_]
                        (is (= ["/some/repo" "feature" "https://github.com/EquiStamp/backoffice.git" "tok"]
                               @captured))))
               (.finally done)))))

(deftest push-branch-without-identity-uses-gits-own-credentials-test
  (async done
         (let [called (atom false)
               {repo :path cleanup :cleanup} (helpers/create-test-repo)]
           (-> (with-redefs [github-oauth/configured-identity (constantly nil)
                             pr/push-with-token! (fn [& _] (reset! called true) (js/Promise.resolve {:success true}))]
                 (pr/push-branch! repo "main" "o" "r"))
               (.then (fn [result]
                        (is (not @called))
                        ;; the repo has no origin, so git's own push fails
                        (is (not (:success result)))))
               (.finally (fn [] (cleanup) (done)))))))
