(ns lights.util
  "Utility functions.")

(defn parse-light-name
  "It's common to have multiple lights nearby, say in a single fixture. We call
  this a 'cluster', and identify the bulbs by having a naming scheme like:

    Kitchen Left, Kitchen Right
    Kitchen A, Kitchen B, ...
    Kitchen 1, Kitchen 2, ...

  This function takes a light map, detects one of these special shapes, and
  returns the hierarchical light name like [\"Kitchen\" 1]. Otherwise names are
  simply [\"some light\"]."
  [name]
  (assert (string? name)
          (str "Expected a string, " (pr-str name)))
  (if-let [match (re-find #"^(.+?)\s+(\d+|[A-Z]|Left|Right)$" name)]
    [(match 1) (match 2)]
    [name]))
