(ns adventure.core
  (:require [clojure.string :as str]
            [clojure.core.match :refer [match]]))

;; # Adventure
;;
;; A starting point for the adventure project.  This runs as-is: you can walk
;; between the two rooms and quit.  Everything else is up to you.
;; See adventure.md for the requirements.

;; # The world

;; room id [North, East, South, West]
(def maze {0  [15 1 5 4]     1 [16 2 6 0]     2 [17 3 7 1]     3 [18 4 8 2]
           4  [19 0 9 3]     5 [0 6 10 9]     6 [1 7 11 5]     7 [2 8 12 6]
           8  [3 9 13 7]     9 [4 5 14 8]     10 [5 11 15 14]  11 [6 12 16 10]
           12 [7 13 17 11]  13 [8 14 18 12]  14 [9 10 19 13]  15 [10 16 0 19]
           16 [11 17 1 15]  17 [12 18 2 16]  18 [13 19 3 17]  19 [14 15 4 18]})
(def maze-size (count maze))

(def base-rooms
  {:furniture-store {:title "in an empty furniture store" :contents #{}
                     :desc "Rows of neatly arranged furniture sit beneath dim fluorescent lights. Everything looks staged, as if waiting for customers who never came."}
   :christmas-room {:title "in a room with a dim Christmas tree" :contents #{}
                    :desc "A lonely Christmas tree stands in the center of the room, its colored lights flickering softly. Dusty presents surround its base."}
   :office {:title "in an office space with yellow wallpaper" :contents #{}
            :desc "Yellow wallpaper covers the walls of this abandoned office. Identical desks stretch into the distance beneath a constant electrical hum."}
   :classroom {:title "in a small classroom" :contents #{}
               :desc "A handful of wooden desks face an old chalkboard. Faint writing covers the board, though none of it makes sense."}
   :conference-room {:title "in a dark conference room" :contents #{}
                     :desc "A long table sits beneath a row of unlit ceiling lights. Several chairs are pulled out, as if a meeting just ended."}
   :art-gallery {:title "in an art gallery with old paintings" :contents #{}
                 :desc "Faded paintings line the walls of this quiet gallery. Their subjects seem strangely familiar, though you cannot remember why."}
   :speakers {:title "in a room full of speakers" :contents #{}
              :desc "Hundreds of speakers cover the walls and floor. A faint whisper occasionally emerges from somewhere within them."}
   :living-room {:title "in a common household living room" :contents #{}
                 :desc "A familiar living room sits perfectly preserved, complete with a television, couch, and family photographs. The television is already on."}
   :concrete-room {:title "in a concrete room" :contents #{}
                   :desc "Bare concrete walls surround a completely empty space. A low rumbling sound echoes from somewhere beneath the floor."}
   :playground {:title "in a playground" :contents #{}
                :desc "A colorful indoor playground sits abandoned beneath flickering lights. The swings move gently despite the absence of wind."}
   :suburban-street {:title "in a walled-in suburban street" :contents #{}
                     :desc "A quiet suburban street stretches between rows of identical houses. Tall concrete walls seal off the sky above."}
   :indoor-pool {:title "in an indoor tiled pool" :contents #{}
                 :desc "A large swimming pool fills the center of this tiled room. The water is perfectly still, and the far end disappears into darkness."}
   :research-outpost {:title "in a research outpost" :contents #{}
                      :desc "Abandoned equipment and scattered documents cover the desks. A computer terminal remains active, displaying an unreadable report."}
   :auditorium {:title "in an auditorium" :contents #{}
                :desc "Rows of empty seats face a brightly lit stage. A microphone emits a faint feedback noise from the center."}
   :corridors {:title "in a room full of corridors" :contents #{}
               :desc "Narrow hallways branch off in every direction, forming an impossible maze. Each corridor looks almost identical."}
   :attic {:title "in an old attic" :contents #{}
           :desc "Dusty boxes and forgotten belongings fill this cramped attic. The wooden ceiling creaks occasionally, though nothing seems to be moving."}
   :bookstore {:title "in a bookstore" :contents #{}
               :desc "Tall bookshelves fill this quiet store. Every book appears to have the same title, printed in a language you cannot recognize."}
   :atrium {:title "in a large atrium" :contents #{}
            :desc "A massive open space stretches several stories upward. Balconies overlook an empty central floor beneath pale fluorescent lighting."}
   :murals {:title "in a room with creepy murals" :contents #{}
            :desc "Strange murals cover every wall, depicting distorted figures and unfamiliar landscapes. Some of the painted faces seem to follow you."}
   :throne-room {:title "in a room with a large throne" :contents #{}
                 :desc "A massive throne sits against the far wall, surrounded by empty space. Its worn surface suggests something occupied it for a very long time."}})

;; assigns each room to the maze randomly
;; lookup with (base-rooms (room-keys 0))
;; => {:title "in an old attic" :contents #{} :desc "..."}

(def room-keys (shuffle (keys base-rooms)))

(defn rand-unique
    [max exclude]
    (let [pick (rand-int max)]
        (if (exclude pick) (rand-unique max exclude) pick)))

(defn build-rooms []
  (into {}
        (for [pos (range maze-size)
              :let [room-id (room-keys pos)
                    [n e s w] (maze pos)
                    dirs {:north (room-keys n)
                          :east  (room-keys e)
                          :south (room-keys s)
                          :west  (room-keys w)}]]
          [room-id (assoc (base-rooms room-id) :dir dirs)])))

(def init-items
  (merge
    (into {} (for [i (range 1 7)]
               [(keyword (str "key" i)) {:name (str "key" i) :desc "A small generic key."}]))
    {:shotgun     {:name "shotgun" :desc "Fires randomly into an adjacent room, then must be dropped."}
     :transporter {:name "transporter" :desc "A single-use emergency transporter."}
     :portal      {:name "portal" :desc "A swirling portal. Requires 3 keys to open and win."}
     :turret1     {:name "turret1" :desc "An automatic turret."}
     :turret2     {:name "turret2" :desc "An automatic turret."}
     :chest1      {:name "chest1" :desc "A locked chest. Use a key to unlock it."}
     :chest2      {:name "chest2" :desc "A locked chest. Use a key to unlock it."}}))


(defn new-game []
  (let [portal (rand-int maze-size)
        key1 (rand-unique maze-size #{portal})
        key2 (rand-unique maze-size #{portal key1})
        key3 (rand-unique maze-size #{portal key1 key2})
        key4 (rand-unique maze-size #{portal key1 key2 key3})
        key5 (rand-unique maze-size #{portal key1 key2 key3 key4})
        key6 (rand-unique maze-size #{portal key1 key2 key3 key4 key5})
        monster1 (rand-unique maze-size #{portal key1 key2 key3 key4 key5 key6})
        monster2 (rand-unique maze-size #{portal key1 key2 key3 key4 key5 key6 monster1})
        turret1 (rand-unique maze-size #{portal key1 key2 key3 key4 key5 key6 monster1 monster2})
        turret2 (rand-unique maze-size #{portal key1 key2 key3 key4 key5 key6 monster1 monster2 turret1})
        chest1 (rand-unique maze-size #{portal key1 key2 key3 key4 key5 key6 monster1 monster2 turret1 turret2})
        chest2 (rand-unique maze-size #{portal key1 key2 key3 key4 key5 key6 monster1 monster2 turret1 turret2 chest1})
        player (rand-unique maze-size #{portal key1 key2 key3 key4 key5 key6 monster1 monster2 turret1 turret2 chest1 chest2})
        ]
        {
          :rooms (build-rooms)
          :items init-items
          :portal portal
          :adventurer player
         :key1 key1 :key2 key2 :key3 key3 :key4 key4 :key5 key5 :key6 key6
         :monster1 monster1 :monster2 monster2
         :turret1 turret1 :turret2 turret2

         :shotgun-chest chest1 :transporter-chest chest2
         :shotgun -1 :transporter -1

         :alive true

         ;; player inventory
         :keys-held 0
         :has-shotgun false :has-transporter false}))

;; item id -> the state key that holds its maze position
(def item-position-keys
  {:key1 :key1 :key2 :key2 :key3 :key3 :key4 :key4 :key5 :key5 :key6 :key6
   :portal :portal
   :turret1 :turret1 :turret2 :turret2
   :chest1 :shotgun-chest :chest2 :transporter-chest
   :shotgun :shotgun :transporter :transporter})

;; names of every item whose position matches the adventurer's
(defn items-here
  [state]
  (let [pos (:adventurer state)]
    (for [[item loc-key] item-position-keys
          :when (= pos (get state loc-key))]
      (get-in state [:items item :name]))))

;; called on entry to a room
(defn what-happens 
  [state]
  ;; print room name + description
  ;; list objects in room
  (let [room-id (room-keys (:adventurer state))
         room    (get-in state [:rooms room-id])
         objects (sort (concat (items-here state)
                               (map name (:contents room))))]
     ;; print room name + description
     (println (str "You are " (:title room) "."))
     (when-not (str/blank? (:desc room))
       (println (:desc room)))
     ;; list objects in room
     (if (empty? objects)
       (println "You see nothing of interest.")
       (println "You see:" (str/join ", " objects)))
     ;; clear the description so it only prints on the first visit
     (assoc-in state [:rooms room-id :desc] "")

     ;; loop until next move
    )
  )


;; main game loop
(defn repl [state])
 (loop [state state]
   (if (= (:status state) :alive)
     (do
       (println "You are in room" (state :adventurer))
       (println "What do you want to do? ([M]ove/[S]hoot/[Q]uit) ")
       (let [choice (read-line)]
         (cond (= choice "M")
               (do (println "[N]orth, [E]ast, [S]outh, or [W]est")
                   (let [direction (read-line)
                         room      (cond (= direction "N") ((maze (state :adventurer)) 0)
                                         (= direction "E") ((maze (state :adventurer)) 1)
                                         (= direction "S") ((maze (state :adventurer)) 2)
                                         (= direction "W") ((maze (state :adventurer)) 3))]
                     (if room
                       (recur (what-happens (assoc state :adventurer room)))
                       (do (println "You can't go there.")
                           (recur state)))))
               (= choice "Q")  (println "Thanks for playing!")
               ;; shoot (not implemented)
              ;;  (= choice "S")
              ;;  (do (println "Enter a vector of up to five rooms.")
              ;;      (recur (what-happens (shoot state (validate-path (state :adventurer) (read-string (read-line))))))))))
     (println "Game over."))))


(defn -main 
  "Initialize the adventure.  Run with `clojure -M:run`."
  []
  (repl(new-game)))

  ;; [& args]
  ;; (loop [state init-state]
  ;;   (let [state (status state)
  ;;         _ (println "What do you want to do?")
  ;;         _ (print "> ")
  ;;         _ (flush)
  ;;         line (read-line)]
  ;;     (if (nil? line)                   ; end of input (Ctrl+D)
  ;;       (quit state)
  ;;       (let [new-state (respond state (canonicalize line))]
  ;;         (when-not (:done new-state)
  ;;           (recur (update-in new-state [:adventurer :tick] inc))))))))
