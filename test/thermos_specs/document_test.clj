;; This file is part of THERMOS, copyright © Centre for Sustainable Energy, 2017-2021
;; Licensed under the Reciprocal Public License v1.5. See LICENSE for licensing details.

(ns thermos-specs.document-test
  (:require [clojure.test :refer [deftest is]]
            [thermos-specs.document :as document]
            [thermos-specs.defaults :as defaults]))

(defn- with-diameters [ds]
  {::document/pipe-costs {:rows (zipmap ds (repeat {:pipe 1}))}})

(deftest non-integer-pipe-diameters
  (is (empty? (document/non-integer-pipe-diameters defaults/default-document))
      "the defaults, which include 1000.0, are fine")
  (is (empty? (document/non-integer-pipe-diameters {})))
  (is (empty? (document/non-integer-pipe-diameters (with-diameters [20 25.0 50]))))
  (is (= [20.1 35.5] (document/non-integer-pipe-diameters
                      (with-diameters [50 35.5 20 20.1])))))
