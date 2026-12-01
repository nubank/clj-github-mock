(defproject dev.nubank/clj-github-mock "0.4.0"
  :description "An emulator of the github api"
  :url "https://github.com/nubank/clj-github-mock"
  :license {:name "EPL-2.0 OR GPL-2.0-or-later WITH Classpath-exception-2.0"
            :url "https://www.eclipse.org/legal/epl-2.0/"}

  :repositories [["publish" {:url "https://clojars.org/repo"
                             :username :env/clojars_username
                             :password :env/clojars_passwd
                             :sign-releases false}]]

  :plugins [[lein-cljfmt "0.9.2"]
            [lein-cloverage "1.2.4"]
            [lein-vanity "0.2.0"]
            [lein-nsorg "0.3.0"]
            [lein-ancient "1.0.0"]]

  ;; Using managed-dependencies to solve conflicts between dependencies
  :managed-dependencies [[com.fasterxml.jackson.core/jackson-annotations "2.23"]
                         [com.fasterxml.jackson.core/jackson-core "2.23.0"]
                         [com.fasterxml.jackson.core/jackson-databind "2.23.0"]
                         [com.fasterxml.jackson.dataformat/jackson-dataformat-cbor "2.23.0"]
                         [com.fasterxml.jackson.dataformat/jackson-dataformat-smile "2.23.0"]
                         [cheshire "6.2.1"]]

  :dependencies [[org.clojure/clojure "1.12.7"]
                 ; NOTE: can't upgrade to 7.X because it doesn't support JDK 11 anymore
                 [org.eclipse.jgit/org.eclipse.jgit "6.10.0.202406032230-r"]
                 [metosin/reitit-ring "0.11.0"]
                 [ring/ring-json "0.5.1"]
                 [ring/ring-mock "0.6.2"]
                 [datascript "1.8.1"]]

  :profiles {:dev {:plugins [[lein-project-version "0.1.0"]]
                   :dependencies [[org.clojure/test.check "1.1.3"]
                                  [nubank/matcher-combinators "3.11.0"]
                                  [metosin/malli "0.20.4"]
                                  [lambdaisland/regal "0.1.175"]
                                  [juji/editscript "0.8.0"]
                                  [reifyhealth/specmonstah "2.1.0"]
                                  [medley "1.4.0"]]}}

  :aliases {"coverage" ["cloverage" "-s" "coverage"]
            "lint"     ["do" ["cljfmt" "check"] ["nsorg"]]
            "lint-fix" ["do" ["cljfmt" "fix"] ["nsorg" "--replace"]]
            "loc"      ["vanity"]})
