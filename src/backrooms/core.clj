(ns adventure.core
  (:require [clojure.string :as str]
            [clojure.core.match :refer [match]]))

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
   {:shotgun     {:name "shotgun" :desc "Fires into a chosen adjacent room (once per move)."}
    :transporter {:name "transporter" :desc "Single-use emergency transporter that warps you when entering a monster or turret room."}
    :portal      {:name "portal" :desc "A swirling portal. Requires more than 2 keys (3+) to unlock and win."}
    :turret1     {:name "turret1" :desc "An automatic turret."}
    :turret2     {:name "turret2" :desc "An automatic turret."}
    :chest1      {:name "chest1" :desc "A locked chest. Costs 1 key to open; contains a shotgun."}
    :chest2      {:name "chest2" :desc "A locked chest. Costs 1 key to open; contains an emergency transporter."}}))

(defn new-game []
  (let [portal   (rand-int maze-size)
        key1     (rand-unique maze-size #{portal})
        key2     (rand-unique maze-size #{portal key1})
        key3     (rand-unique maze-size #{portal key1 key2})
        key4     (rand-unique maze-size #{portal key1 key2 key3})
        key5     (rand-unique maze-size #{portal key1 key2 key3 key4})
        key6     (rand-unique maze-size #{portal key1 key2 key3 key4 key5})
        monster1 (rand-unique maze-size #{portal key1 key2 key3 key4 key5 key6})
        monster2 (rand-unique maze-size #{portal key1 key2 key3 key4 key5 key6 monster1})
        turret1  (rand-unique maze-size #{portal key1 key2 key3 key4 key5 key6 monster1 monster2})
        turret2  (rand-unique maze-size #{portal key1 key2 key3 key4 key5 key6 monster1 monster2 turret1})
        chest1   (rand-unique maze-size #{portal key1 key2 key3 key4 key5 key6 monster1 monster2 turret1 turret2})
        chest2   (rand-unique maze-size #{portal key1 key2 key3 key4 key5 key6 monster1 monster2 turret1 turret2 chest1})
        player   (rand-unique maze-size #{portal key1 key2 key3 key4 key5 key6 monster1 monster2 turret1 turret2 chest1 chest2})]
    {:rooms (build-rooms)
     :items init-items
     :portal portal
     :adventurer player
     :key1 key1 :key2 key2 :key3 key3 :key4 key4 :key5 key5 :key6 key6
     :monster1 monster1 :monster2 monster2
     :turret1 turret1 :turret2 turret2
     :shotgun-chest chest1 :transporter-chest chest2
     :shotgun -1 :transporter -1
     :alive true
     :won false
     :keys-held 0
     :has-shotgun false
     :shotgun-used-this-turn false
     :has-transporter false}))

;; Helpers

(def key-fields [:key1 :key2 :key3 :key4 :key5 :key6])
(def dir-index {"N" 0 "E" 1 "S" 2 "W" 3})

(defn keys-in-room [state pos]
  (filter #(= (get state %) pos) key-fields))

(defn hazard-in-room? [state pos]
  (some #(= (get state %) pos) [:monster1 :monster2 :turret1 :turret2]))

(defn rand-nth-unique
  [m-pos exclude]
  (let [pick (rand-nth m-pos)]
    (if (exclude pick) (rand-nth-unique m-pos exclude) pick)))

(defn move-monsters [state]
  (let [move-one (fn [m-pos]
                   (if (neg? m-pos)
                     m-pos
                     (rand-nth-unique (maze m-pos) #{(:adventurer state)})))]
    (-> state
        (update :monster1 move-one)
        (update :monster2 move-one))))

(defn describe-room
  "Prints full description on first visit (when :desc is non-blank), then clears :desc for short visits."
  [state pos]
  (let [room-id (room-keys pos)
        room    (get-in state [:rooms room-id])]
    (println (str "\nYou are " (:title room) "."))
    (if-not (str/blank? (:desc room))
      (do
        (println (:desc room))
        (assoc-in state [:rooms room-id :desc] ""))
      (do
        (println "(You have been in this room before.)")
        state))))

(defn resolve-entry
  "Checks monster/turret hazard (auto-using emergency transporter if held), then prints room description."
  [state]
  (let [pos (:adventurer state)]
    (cond
      (and (hazard-in-room? state pos) (:has-transporter state))
      (let [dest (rand-int maze-size)]
        (println "\nEMERGENCY TRANSPORTER ACTIVATED. TELEPORTING TO RANDOM ROOM.")
        (recur (-> state
                   (assoc :adventurer dest)
                   (assoc :has-transporter false))))

      (hazard-in-room? state pos)
      (do
        (println "\nYou died.")
        (assoc state :alive false))

      :else
      (describe-room state pos))))

(defn print-room-alerts [state]
  (let [pos (:adventurer state)
        adj (set (maze pos))]
    (when (seq (keys-in-room state pos))
      (println "There is a key in this room"))
    (when (or (= (:shotgun-chest state) pos) (= (:transporter-chest state) pos))
      (println "There is a locked chest in this room"))
    (when (= (:portal state) pos)
      (println "There is a portal in this room"))
    (when (= (:shotgun state) pos)
      (println "There is a dropped shotgun in this room"))
    (when (= (:transporter state) pos)
      (println "There is a dropped transporter in this room"))
    (when (adj (:monster1 state))
      (println "You hear a growl in an adjacent room"))
    (when (adj (:monster2 state))
      (println "You hear a growl in an adjacent room"))
    (when (adj (:turret1 state))
      (println "You hear a turret nearby"))
    (when (adj (:turret2 state))
      (println "You hear a turret nearby"))))

(defn fire-shotgun-at [state dir-str]
  (let [pos     (:adventurer state)
        dir-idx (dir-index dir-str)
        target  ((maze pos) dir-idx)
        hit-m1? (= (:monster1 state) target)
        hit-m2? (= (:monster2 state) target)
        hit-t1? (= (:turret1 state) target)
        hit-t2? (= (:turret2 state) target)]
    (println (str "You fire the shotgun into adjacent room " target "!"))
    (when hit-m1? (println "You killed a monster!"))
    (when hit-m2? (println "You killed a monster!"))
    (when hit-t1? (println "You destroyed a turret!"))
    (when hit-t2? (println "You destroyed a turret!"))
    (-> state
        (assoc :shotgun-used-this-turn true)
        (cond-> hit-m1? (assoc :monster1 -1))
        (cond-> hit-m2? (assoc :monster2 -1))
        (cond-> hit-t1? (assoc :turret1 -1))
        (cond-> hit-t2? (assoc :turret2 -1)))))


(defn print-inventory [state]
  (println "\n--- Inventory ---")
  (println "Keys held:" (:keys-held state))
  (if (:has-shotgun state)
    (println (str "Shotgun: Yes (fired this move: "
                  (:shotgun-used-this-turn state) ") - "
                  (get-in state [:items :shotgun :desc])))
    (println "Shotgun: No"))
  (if (:has-transporter state)
    (println (str "Emergency transporter: Yes - "
                  (get-in state [:items :transporter :desc])))
    (println "Emergency transporter: No"))
  (println "-----------------"))



;; Main Game Loop

(defn repl [init-state]
  (loop [state (describe-room init-state (:adventurer init-state))]
    (cond
      (:won state)
      (println "\nYou unlocked the portal! YOU WIN!")

      (not (:alive state))
      (println "\nGame over.")

      :else
      (let [pos (:adventurer state)]
        (print-room-alerts state)
        (println "Commands:
[N/E/S/W] Move | [I] Inventory | [K] Take Key | [G] Take Shotgun | [T] Take Transporter |
[O] Open Chest | [P] Unlock Portal | [F] Fire Shotgun | [Q] Quit")
        (print "> ")
        (flush)
        (let [input (str/upper-case (str/trim (or (read-line) "Q")))]
          (cond
            ;; Move NSEW -> monsters move -> resolve hazard/transporter & room description -> reset per-move shotgun flag
            (contains? dir-index input)
            (let [next-room ((maze pos) (dir-index input))
                  next-state (-> state
                                 (assoc :adventurer next-room)
                                 resolve-entry
                                 move-monsters 
                                 (assoc :shotgun-used-this-turn false))]
              (recur next-state))

            (= input "I")
            (do
              (print-inventory state)
              (recur state))

            ;; Pick up key in room
            (= input "K")
            (if-let [k (first (keys-in-room state pos))]
              (do
                (println "You picked up a key.")
                (recur (-> state
                           (assoc k -1)
                           (update :keys-held inc))))
              (do
                (println "There is no key in this room.")
                (recur state)))

            ;; Pick up shotgun in room (drop transporter if held)
            (= input "G")
            (if (= (:shotgun state) pos)
              (do
                (println "You picked up the shotgun.")
                (when (:has-transporter state)
                  (println "You dropped your emergency transporter in this room."))
                (recur (-> state
                           (assoc :shotgun -1)
                           (assoc :has-shotgun true)
                           (cond-> (:has-transporter state)
                             (assoc :has-transporter false :transporter pos)))))
              (do
                (println "There is no shotgun in this room.")
                (recur state)))

            ;; Pick up transporter in room (drop shotgun if held)
            (= input "T")
            (if (= (:transporter state) pos)
              (do
                (println "You picked up the emergency transporter.")
                (when (:has-shotgun state)
                  (println "You dropped your shotgun in this room."))
                (recur (-> state
                           (assoc :transporter -1)
                           (assoc :has-transporter true)
                           (cond-> (:has-shotgun state)
                             (assoc :has-shotgun false :shotgun pos)))))
              (do
                (println "There is no transporter in this room.")
                (recur state)))

            ;; Open chest1 or chest2 when keys-held > 0 (consumes 1 key)
            (= input "O")
            (cond
              (<= (:keys-held state) 0)
              (do
                (println "You need at least 1 key to open a chest.")
                (recur state))

              (= (:shotgun-chest state) pos)
              (do
                (println "You opened a chest. Shotgun is now in this room. (-1 key)")
                (recur (-> state
                           (assoc :shotgun-chest -1)
                           (assoc :shotgun pos)
                           (update :keys-held dec))))

              (= (:transporter-chest state) pos)
              (do
                (println "You opened a chest. Transporter is now in this room. (-1 key)")
                (recur (-> state
                           (assoc :transporter-chest -1)
                           (assoc :transporter pos)
                           (update :keys-held dec))))

              :else
              (do
                (println "There is no chest in this room.")
                (recur state)))

            ;; Unlock portal when portal in room and keys-held > 2
            (= input "P")
            (cond
              (not= (:portal state) pos)
              (do
                (println "There is no portal in this room.")
                (recur state))

              (<= (:keys-held state) 2)
              (do
                (println "You need more than 2 keys (at least 3) to unlock the portal.")
                (recur state))

              :else
              (recur (assoc state :won true)))

            ;; Fire shotgun into a chosen adjacent room (once per move; stops working if a monster dies)
            (= input "F")
            (cond
              (not (:has-shotgun state))
              (do
                (println "You do not have the shotgun.")
                (recur state))

              (:shotgun-used-this-turn state)
              (do
                (println "You already fired the shotgun this move.")
                (recur state))

              :else
              (do
                (println "Choose adjacent room to shoot: [N]orth, [E]ast, [S]outh, or [W]est")
                (print "Direction> ")
                (flush)
                (let [dir-choice (str/upper-case (str/trim (or (read-line) "")))]
                  (if (contains? dir-index dir-choice)
                    (recur (fire-shotgun-at state dir-choice))
                    (do
                      (println "Invalid direction.")
                      (recur state))))))

            (= input "Q")
            (println "Thanks for playing!")

            :else
            (do
              (println "Unknown command.")
              (recur state))))))))

(defn -main
  "Initialize the adventure. Run with `clojure -M:run`." 
  []
  (println "
\"If you're not careful and you noclip out of reality in the wrong areas,
you'll end up in the Backrooms, 
where it's nothing but the stink of old moist carpet, the madness of mono-yellow, 
the endless background noise of fluorescent lights at maximum hum-buzz, 
and approximately six hundred million square miles of randomly segmented empty rooms to be trapped in. 
God save you if you hear something wandering around nearby, because it sure as hell has heard you\"
— First online description of the Backrooms, anonymous
            
You have just fallen into the Backrooms. Each room you find yourself in feels like something you've seen before, but dead and uncanny. You are not safe.

GAME RULES:
 - You don't know where you are, but you know the rooms you have visited before.
 - There is danger lurking. Humanoid monsters are abound, as well as turrets left by a company exploring the Backrooms.
 - You can hear both monsters and turrets when they are in adjacent rooms.
 - Monsters can move around each time you move. Turrets do not.
 - The company has also left survival tools behind. You need to first forage for keys to use these tools.
 -  Getting a key can allow you to unlock a chest which may have a shotgun which you can fire into adjacent rooms, or a one-time emergency transporter.
 - You can only hold one tool (either shotgun or transporter) at any time.
 - If you are in a situation where you would otherwise die, the emergency transporter will teleport you to a random room, possibly a dangerous one.
 - Getting 3 keys will allow you to use and unlock a portal, which is the only way you are guaranteed to survive, thereby winning the game.")
  (repl (new-game)))

