(ns ants.v3.reader
  "Versioned text-to-observation boundary. Unknown text is not an observation.")

(def reader-version :ants.v3/reader-v1)

;; Keep this table separate from what the sensor emits. A new sensor sentence
;; is unread until a reader version explicitly accepts it.
(def reply-table
  {"You are at the nest." :nest-here
   "There is food here." :food-here
   "You smell food nearby." :food-scent
   "A key lies here." :key-here
   "A locked door bars the way." :locked-door
   "You cannot do that here." :blocked
   "You notice nothing unusual." :nothing})

(defn read-reply [text]
  (get reply-table text {:status :unread :text text}))
