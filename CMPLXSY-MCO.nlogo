extensions [py palette]

globals [
  waiting-height
  stairs-width
  floors
  skip-floor
  floor-height
  elevator-size
  waiting-times        ;; list of waiting times of students who boarded or took stairs
  avg-waiting-time     ;; average queue time for display/plotting
  on-time-count
  late-count
  total-on-time        ;; total students who arrived on time
  total-late           ;; total students who were late
]

; creates a type of agent called students (plural) or student (singular)
breed [students student]
breed [elevators elevator]

; -----------NEW V.2--------------------
students-own [
  energy
  desired-floor
  time-before-class
  state                ;; "queuing" | "riding" | "done" -----------NEW V.2--------------------
  target-elev          ;; the elevator this student queues for (an elevator agent) -----------NEW V.2--------------------
  exit-floor
  stair-floor             ;; the floor the student is currently on while using stairs -----------NEW V.3--------------------
  stairs-up-steps         ;; how many floors they've already climbed this stairs trip -----------NEW V.3--------------------
  late?
  queue-start-time
]

elevators-own [
  direction            ;; 1 = up, -1 = down
  elev-id              ;; unique elevator ID (1, 2, 3, …)
  available-floors     ;; list of floors this elevator can stop at
  state                ;; "idle" | "moving-up" | "returning" -----------NEW V.2--------------------
  riders               ;; agentset of students inside this elevator -----------NEW V.2--------------------
  stops                ;; list of remaining floors to visit (ascending) -----------NEW V.2--------------------
  next-stop            ;; current target floor -----------NEW V.2--------------------
  active?    ;; <-----------NEW V.3--------------------
]
;; ---------------------------------------- see code above

patches-own [
  is-what              ; waiting-area, stairs, elevator-shaft, separator
  current-floor
]

to setup
  clear-all
  initialize-globals
  setup-patches
  draw-building-labels
  setup-elevators
  setup-students  ;; <-----------NEW V.2-------------------- uncommented this one
  set-available-floors-from-input   ;; <-- add this ;; <-----------NEW V.2--------------------
  update-floor-colors
  set waiting-times []
  set avg-waiting-time 0
  set on-time-count 0
  set late-count 0
  set total-on-time 0
  set total-late 0
  reset-ticks
end

to go
  spawn-dynamically                   ;; <--- NEW (runs only if spawn-unlimited? is on)
  update-queues
  run-elevators
  stairs-step
  update-student-timers-and-colors
  ;; stop the simulation once everyone is gone
  if not any? students [ stop ]
  if not empty? waiting-times [
  set avg-waiting-time mean waiting-times
  ]

  set on-time-count count students with [not late?]
  set late-count count students with [late?]
  update-plot
  tick
end

; --- SET-UP FUNCTIONS ----

to initialize-globals
  set stairs-width 10
  set floors 20
  set skip-floor 13
  set floor-height 5
  set elevator-size 5
end

to setup-patches
  ;; Reset
  ask patches [
    set pcolor rgb 220 220 220
    set is-what ""
    set current-floor 0
  ]

  let total-height (max-pycor - min-pycor + 1)

  ;; Calculate total floors height (exclude skipped floor)
  let actual-floors floors - 1
  let floors-height floor-height * actual-floors

  ;; Calculate leftover for waiting area at bottom
  set waiting-height total-height - floors-height
  if waiting-height < 3 [ set waiting-height 3 ]

  let usable-width (world-width - (2 * stairs-width))
  let spacing floor (usable-width / num-elevators)
  let start-x (min-pxcor + stairs-width) + (spacing / 2)

  ;; ==== Waiting area ====
  ask patches with [pycor < (min-pycor + waiting-height)] [
    set pcolor brown
    set is-what "waiting-area"
    set current-floor 1
  ]

  ;; Left waiting lane — same as waiting area
  ask patches with [
    pycor < (min-pycor + waiting-height) and
    pxcor < (min-pxcor + stairs-width)
  ] [
    set pcolor brown
    set is-what "waiting-area"
  ]

  ;; Right waiting lane — same as waiting area
  ask patches with [
    pycor < (min-pycor + waiting-height) and
    pxcor > (max-pxcor - stairs-width)
  ] [
    set pcolor brown
    set is-what "waiting-area"
  ]

  ;; ==== Stairs ====
  ask patches with [pxcor < (min-pxcor + stairs-width) and pycor >= (min-pycor + waiting-height)] [
    set pcolor scale-color yellow 70 0 140
    set is-what "stairs"
  ]
  ask patches with [pxcor > (max-pxcor - stairs-width) and pycor >= (min-pycor + waiting-height)] [
    set pcolor scale-color yellow 70 0 140
    set is-what "stairs"
  ]

  ;; ==== Elevator shafts ====
  let elev-x start-x
  repeat num-elevators [
    ask patches with [
      pxcor >= (elev-x - (elevator-size - 1) / 2) and
      pxcor <= (elev-x + (elevator-size - 1) / 2) and
      pycor >= (min-pycor + waiting-height)
    ] [
      set pcolor rgb 50 50 50
      set is-what "elevator-shaft"
    ]
    set elev-x elev-x + spacing
  ]

  ;; ==== Assign floors & draw separators ====
  let y (min-pycor + waiting-height)
  let flr 1
  while [flr <= floors] [
    if flr != skip-floor [
      ask patches with [pycor > y and pycor <= (y + floor-height)] [
      set current-floor flr
    ]
      ask patches with [pycor = (y + floor-height)] [
        set pcolor rgb 100 100 100
        set is-what "separator"
      ]
      set y y + floor-height
    ]
    set flr flr + 1
  ]

  ask patches with [pycor = (min-pycor + waiting-height)] [
    set pcolor rgb 80 80 80
    set is-what "separator"
  ]
end

to update-floor-colors
  ;; clear old labels and reset shaft color
  ask patches with [is-what = "elevator-shaft" and current-floor > 0] [
    set pcolor rgb 50 50 50
    set plabel ""
  ]

  ;; which/what elevator ids are currently typed? [] when blank
  let selected-ids parse-id-list elevator-id-input

  ;; draw one label per floor for each shaft
  ask elevators [
    let cx round xcor
    let allowed available-floors
    let show-O? member? elev-id selected-ids  ;; <- this is the gate with the input

    ;; y of the middle of floor 1, then step up one floor-height each time
    let y mid-floor-y 1
    let flr 1
    while [flr <= floors] [
      if flr != skip-floor [
        let ch "X"
        if show-O? and member? flr allowed [ set ch "O" ]
        ask patch cx y [
          set plabel ch
          set plabel-color white
        ]
        set y y + floor-height
      ]
      set flr flr + 1
    ]
  ]
end

;; helper: middle Y for a given floor number (1..floors), skipping skip-floor
to-report mid-floor-y [flr]
  let base (min-pycor + waiting-height)
  let bands (flr - 1)
  if flr > skip-floor [ set bands (bands - 1) ]
  report base + bands * floor-height + (floor-height / 2)
end

to-report stairs-energy-cost [from-floor to-floor]
  let n abs (to-floor - from-floor)
  if to-floor <= from-floor [
    report n * energy-down-per-floor
  ]
  ;; up cost grows by 10% per floor climbed
  report energy-up-base * (n + 0.1 * n * (n - 1) / 2)
end


to draw-building-labels
  let label-x (min-pxcor + stairs-width / 2) + 3

  let y-start (min-pycor + waiting-height)
  let y-pos y-start
  let floor-index 1

  while [floor-index <= floors] [
    if floor-index != skip-floor [
      let label-y y-pos + (floor-height / 2)
      ask patch label-x label-y [
        set plabel word "Floor " floor-index
        set plabel-color black
      ]
      set y-pos y-pos + floor-height
    ]
    set floor-index floor-index + 1
  ]

  set label-x -23
  let label-y (min-pycor + waiting-height / 2) + 4
  ask patch label-x label-y [
    set plabel "Waiting Area"
    set plabel-color black
  ]
end

;; -----------NEW V.3-------------------- code below

to setup-students
  let y0 (min-pycor + 1)
  let left-x  (min-pxcor + 2)
  let right-x (max-pxcor - 2)

  create-students num-students [
    set queue-start-time 0
    set shape "circle"
    set size 0.8
    set color white

    set energy random 100
    set time-before-class 120 + random 90

    ;; desired ∈ {3..floors} excluding 13
    let valid-floors remove skip-floor (range 3 (floors + 1))
    set desired-floor one-of valid-floors

    set state "queuing"
    set target-elev nobody
    set exit-floor desired-floor
    set stair-floor 1
    set stairs-up-steps 0

    ;; spawn from lower left or lower right
    ifelse (random 2 = 0)
      [ setxy left-x  y0 ]
      [ setxy right-x y0 ]
  ]
end

to update-queues
  ask students with [state = "queuing"] [
    ;; quick “late ⇒ stairs” rule driven by sliders
        ;; ---- decide whether to switch to stairs right now
    let go-stairs? false

    ;; late: flip the slider probability (0..1) to go stairs
    if time-before-class <= 0 [
      if random-float 1.0 < late-stairs-prob [ set go-stairs? true ]
    ]

    ;; urgent but not late: prefer stairs only if we still have enough energy
    if (not go-stairs?) and (time-before-class <= time-urgent-threshold) and (energy >= energy-low-threshold) [
      set go-stairs? true
    ]

    if go-stairs? [
      set waiting-times lput (ticks - queue-start-time) waiting-times
      set state "stairs"
      set stair-floor 1
      set stairs-up-steps 0
      ;; pay the energy for the whole stairs trip from floor 1 to desired
      set energy max list 0 (energy - (stairs-energy-cost 1 desired-floor))
      stop
    ]

    ;; otherwise: pick an elevator line (prefer idle-at-1, shortest queue)
    let dest desired-floor
    let default-served remove skip-floor (range 1 (floors + 1))

    let idle-cands elevators with
      [ active? and state = "idle" and current-floor = 1
        and member? dest (ifelse-value (empty? available-floors)
                                       [ default-served ]
                                       [ available-floors ]) ]
    let chosen nobody
    if any? idle-cands [
      set chosen min-one-of idle-cands
        [ count students with [state = "queuing" and target-elev = myself] ]
    ]
    if chosen = nobody [
      let all-cands elevators with
        [ active? and member? dest (ifelse-value (empty? available-floors)
                                     [ default-served ]
                                     [ available-floors ]) ]
      if any? all-cands [
        set chosen min-one-of all-cands
          [ count students with [state = "queuing" and target-elev = myself] ]
      ]
    ]

    if chosen != nobody [
      if (target-elev = nobody) or not
         ([state] of target-elev = "idle" and [current-floor] of target-elev = 1) [
        set target-elev chosen
      ]
    ]

    ;; stand in line by our target elevator
    if target-elev != nobody [
      let anchor-x round [xcor] of target-elev
      let front-y  (min-pycor + waiting-height - 1)   ;; right under the first separator line
      let rank count other students with
      [ state = "queuing"
        and target-elev = [target-elev] of myself
        and who < [who] of myself ]
      let gx anchor-x
      let gy front-y - rank                            ;; queue grows downward into the brown area
      if distancexy gx gy > 0.1 [
        facexy gx gy
        fd 0.8                                         ;; a bit snappier walking
      ]
    ]
  ]
end


;; -------------------------------------- code above

to setup-elevators
  create-elevators num-elevators [
    set shape "square"
    set color green
    palette:set-transparency 30
    set size elevator-size
    set direction 1
    set elev-id (who - min [who] of elevators + 1)
    set available-floors []   ;; default: none (or set mamaya sa UI)
    set state "idle"
    set current-floor 1
    set riders no-turtles
    set stops []
    set next-stop 1
    set active? false ;; -----------NEW V.2--------------------

    let usable-width (world-width - (2 * stairs-width))
    let spacing floor (usable-width / num-elevators)
    let start-x (min-pxcor + stairs-width) + (spacing / 2)

    let i (elev-id - 1)
    let xpos start-x + i * spacing
    setxy xpos (mid-floor-y 1)       ;; sit at floor 1 center -----------NEW V.2--------------------
  ]
end

;; --- Elevator floor selection controls ---

; -----------NEW V.2--------------------
to set-available-floors-from-input
  ;; IDs that are enabled (e.g., "1,3,4")
  let ids parse-id-list elevator-id-input

  ;; floors list (filter out 13)
  let floors-list parse-floors-string afloors-input
  set floors-list filter [ f -> f >= 1 and f <= floors and f != skip-floor ] floors-list
  set floors-list sort remove-duplicates floors-list

  ;; mark active/inactive + park inactive ones at floor 1 (red)
  ask elevators [
    set active? member? elev-id ids
    if not active? [
      set available-floors []
      set state "idle"
      set riders no-turtles
      set stops []
      set next-stop 1
      set current-floor 1
      set ycor (mid-floor-y 1)
      set color red
      palette:set-transparency 30
    ]
  ]

  ;; apply floors only to active cars
  foreach ids [ eid ->
    ask elevators with [elev-id = eid] [
      set available-floors floors-list
      set color green
      palette:set-transparency 30
    ]
  ]

  update-floor-colors
end

; -------------------------------------- code above

to-report parse-id-list [s]
  ;; reuse the existing number parser
  let nums parse-floors-string s          ;; e.g., "1,2  4" -> [1 2 4]

  ;; keep only valid ids and dedupe
  let ids filter [id -> id >= 1 and id <= count elevators] nums
  report remove-duplicates ids
end

to-report available-floors-of [eid]
  let es (elevators with [ elev-id = eid ])
  ifelse any? es
    [ report [available-floors] of one-of es ]
    [ report [] ]
end

to-report elevator-serves-floor? [eid flr]
  report member? flr available-floors-of eid
end

to-report parse-elevator-id [s]
  if not is-string? s [ report false ]
  let maybe false
  carefully [ set maybe read-from-string s ] [ set maybe false ]
  if not is-number? maybe [ report false ]
  let eid floor maybe
  if eid < 1 [ report false ]
  if eid > count elevators [ report false ]
  report eid
end

to-report parse-floors-string [s]
  if not is-string? s [ report [] ]
  ;; normalize separators to spaces
  let text replace-items s ["," "\n" "\t"] " "

  ;; scan characters, build tokens separated by spaces
  let nums []
  let buf ""
  let i 0
  while [ i < length text ] [
    let ch substring text i (i + 1)
    ifelse ch = " "
    [
      if buf != "" [
        let maybe false
        carefully [ set maybe read-from-string buf ] [ set maybe false ]
        if is-number? maybe [ set nums lput (floor maybe) nums ]
        set buf ""
      ]
    ]
    [
      set buf (word buf ch)
    ]
    set i i + 1
  ]

  ;; flush last token
  if buf != "" [
    let maybe false
    carefully [ set maybe read-from-string buf ] [ set maybe false ]
    if is-number? maybe [ set nums lput (floor maybe) nums ]
  ]
  report nums
end

to-report replace-items [txt subs repl]
  let out txt
  foreach subs [ sub -> set out str-replace-item out sub repl ]
  report out
end

; renamed to avoid conflict with NetLogo primitive 'replace-item' idk why it isn't working on this version
to-report str-replace-item [txt sub repl]
  if not is-string? txt [ report txt ]
  let out txt
  while [position sub out != false] [
    let i position sub out
    set out (word substring out 0 i repl substring out (i + length sub) length out)
  ]
  report out
end

; --- ELEVATOR MOVEMENT ----

; -----------NEW V.2-------------------- removed the to move-elevators and replace it with the to run

to run-elevators
  ;; 1) keep inactive cars parked & red ;; ------------------------V.3 ---------------
  ask elevators with [not active?] [
    set state "idle"
    set riders no-turtles
    set stops []
    set next-stop 1
    if current-floor != 1 [
      set current-floor 1
      set ycor (mid-floor-y 1)
    ]
    set color red
    palette:set-transparency 30
  ]
  ;; --- 2) Board at floor 1; leave only if FULL or nobody else is waiting for THIS elev ---
  ask elevators with [active? and state = "idle" and current-floor = 1] [
  ;; served floors for this car (compute ONCE)
  let served [available-floors] of self
  if empty? served [ set served remove skip-floor (range 1 (floors + 1)) ]
  set served remove skip-floor served

  ;; FIFO queue for this car
  let q sort students with [ state = "queuing" and target-elev = myself ]
  let seats   max list 0 (elev-max-capacity - count riders)
  let boarded no-turtles
  let j 0

  while [ (seats > 0) and (j < length q) ] [
      let s    item j q
      let dest [desired-floor] of s

    ;; choose exit-floor & eligibility
      let eligible?  true
      let exitfloor  false

      if member? dest served [
      set exitfloor dest
      ]
      ;; choose exit-floor if not a direct stop
      if exitfloor = false [
  ;; nearest stops relative to dest
        let floors-below filter [ f -> f < dest ] served
        let floors-above filter [ f -> f > dest ] served

  ;; nothing above or below -> cannot use this elevator
        if (not any? floors-below) and (not any? floors-above) [
          set eligible? false
  ]

  ;; only BELOW exists
  if eligible? and (exitfloor = false) and any? floors-below and (not any? floors-above) [
    ;; if desired is >4 floors ABOVE the highest served, wait
    if dest - (max served) > 4 [ set eligible? false ]
    if eligible? [ set exitfloor max floors-below ]
  ]

  ;; only ABOVE exists
  if eligible? and (exitfloor = false) and (not any? floors-below) and any? floors-above [
    set exitfloor min floors-above
  ]

  ;; both sides exist
        if eligible? and (exitfloor = false) and any? floors-below and any? floors-above [
          let below     max floors-below
          let above     min floors-above
          let down-flrs (above - dest)
          let up-flrs   (dest - below)
          let down-cost down-flrs * energy-down-per-floor
          let up-cost   energy-up-base * (up-flrs + 0.1 * up-flrs * (up-flrs - 1) / 2)
          ifelse up-cost < down-cost
          [ set exitfloor below ]
          [ set exitfloor above ]
        ]
]

    ;; board if eligible
    if eligible? and (exitfloor != false) [
      ask s [
        set waiting-times lput (ticks - queue-start-time) waiting-times
        set state "riding"
        set exit-floor exitfloor
        move-to myself
      ]
      set boarded (turtle-set boarded s)
      set seats seats - 1
    ]

    set j j + 1
  ]

  if any? boarded [ set riders (turtle-set riders boarded) ]

  ;; idle = green
  set color green
  palette:set-transparency 30
  layout-riders-at riders xcor ycor

  ;; depart when full or no more eligibles waiting here
;; were there still eligible riders we did NOT board?
let eligible-left? false
let k 0
while [ (k < length q) and (not eligible-left?) ] [
  let s item k q
  if not member? s boarded [
    let dest [desired-floor] of s
    ;; compute if s could ride this car now (same logic as above)
    let ef false
    if member? dest served [ set ef dest ]
    if ef = false [
      let floors-below filter [ f -> f < dest ] served
      let floors-above filter [ f -> f > dest ] served
      if any? floors-below or any? floors-above [
        if not ( (not any? floors-above) and (dest - (max served)) > 4 ) [
          set ef true   ;; there exists some exit-floor for s on this car
        ]
      ]
    ]
    if ef != false [ set eligible-left? true ]
  ]
  set k k + 1
]

if (count riders > 0) and ((count riders = elev-max-capacity) or (not eligible-left?)) [
  let dests remove skip-floor [exit-floor] of riders
  if not empty? dests [
    set next-stop max dests
    set state "moving-up"
    set color blue
    palette:set-transparency 30
  ]
]
]

;; --- 3) Go straight to highest floor (skip 13). Drop on the way up too. ---
ask elevators with [active? and state = "moving-up"] [
  set color blue
  palette:set-transparency 30
  if current-floor < next-stop [
    set current-floor current-floor + 1
    if current-floor = skip-floor [ set current-floor current-floor + 1 ]
    set ycor (mid-floor-y current-floor)

    ;; drop riders whose exit-floor is this floor
    let drop riders with [exit-floor = current-floor]
        if any? drop [
      ask drop [
          ifelse desired-floor = exit-floor
          [ mark-finished ]   ;; was: die
          [
            set energy max list 0 (energy - stairs-energy-cost exit-floor desired-floor)
            set state "stairs"
            set stair-floor exit-floor
            set stairs-up-steps 0
          ]
        ]
      set riders (riders with [exit-floor != current-floor])
    ]


    layout-riders-at riders xcor ycor
  ]

  if current-floor = next-stop [
    set state "returning"
    set color green
    palette:set-transparency 30
  ]
]
;; --- 4) Return to floor 1; do NOT drop riders while going down ---
ask elevators with [active? and state = "returning"] [
  set color green
  palette:set-transparency 30
  if current-floor > 1 [
    set current-floor current-floor - 1
    if current-floor = skip-floor [ set current-floor current-floor - 1 ]
    set ycor (mid-floor-y current-floor)
    layout-riders-at riders xcor ycor
  ]
  ;; once at ground, go idle (cars should be empty because everyone
  ;; already dropped during the upward trip)
  if current-floor = 1 [ set state "idle" ]
]


end


to layout-riders-at [rs cx cy]
  if not any? rs [ stop ]
  let n count rs
  let cols 2
  let xgap 0.6
  let ygap 0.6
  let rows ceiling (n / cols)

  let riders-list sort rs
  let i 0
  while [i < n] [
    let r    item i riders-list
    let col  (i mod cols)
    let row  floor (i / cols)
    let ox   (col - ((cols - 1) / 2)) * xgap
    let oy   (row - ((rows - 1) / 2)) * ygap
    ask r [ setxy (cx + ox) (cy + oy) ]
    set i i + 1
  ]
end

;; -------------------------------------- see code above

; --- Stairs Logic  ----
to stairs-step
  ask students with [state = "stairs"] [
    ;; if we're already on the stairs for our stair-floor, disappear now
    if ([is-what] of patch-here = "stairs") and ([current-floor] of patch-here = stair-floor) [
      mark-finished
      stop
    ]

    ;; otherwise walk toward the nearest stairs patch on our stair-floor
    let target min-one-of patches
                 with [ is-what = "stairs"
                        and current-floor = [stair-floor] of myself ]
                 [ distance myself ]
    if target != nobody [
      face target
      fd 0.9
      if distance target < 0.4 [ mark-finished ]   ;; reached the stairs -> disappear
    ]
  ]
end


; --- STUDENT MOVEMENT ----

to update-student-timers-and-colors
  ask students [
    set time-before-class time-before-class - 1
    set late? (time-before-class <= 0)

    ;; energy -> color: High/Med/Low/Very low
    if      energy >= 75 [ set color green ]
    if (energy < 75) and (energy >= 50) [ set color yellow ]
    if (energy < 50) and (energy >= 25) [ set color orange ]
    if      energy < 25 [ set color red   ]
  ]
end

to move-towards-stairs
  let stair-patch min-one-of patches with [is-what = "stairs"] [distance myself]
  if stair-patch != nobody [
    face stair-patch
    fd 10
  ]
end

to move-towards-elevator
  let elevator-patch min-one-of patches with [is-what = "available-elevator"] [distance myself]
  if elevator-patch != nobody [
    face elevator-patch
    fd 10
  ]
end

to calculate-decision
  if energy < 20 [
    move-towards-elevator
  ]
  if energy >= 20 [
    move-towards-stairs
  ]
end

;; ---------- Waiting-area fullness & dynamic spawning ----------

to-report waiting-occupancy-percent
  ;; % of a rough capacity estimate filled by queuing students
  let waiting patches with [is-what = "waiting-area"]
  let people count students with [
    state = "queuing" and [is-what] of patch-here = "waiting-area"
  ]
  ;; capacity ~ (#patches / patches-per-person). Keep it >= 1.
  let ppp (ifelse-value (is-number? waiting-patches-per-person and waiting-patches-per-person > 0)
             [ waiting-patches-per-person ] [ 6 ])
  let capacity max list 1 (count waiting / ppp)
  let pct (people / capacity) * 100
  report min list 100 pct
end

to spawn-dynamically
  if not spawn-unlimited? [ stop ]           ;; quick exit if feature is off

  let pct waiting-occupancy-percent
  if pct < waiting-fill-threshold [
    ;; base amount
    let n spawn-base-per-tick

    ;; peak-hours: with probability peak-hours-chance, boost by +peak-hours-bonus
    if peak-hours? and (random-float 1.0 < peak-hours-chance) [
      set n round (n * (1 + peak-hours-bonus))
    ]
    if n > 0 [ spawn-students-batch n ]
  ]
end

to spawn-students-batch [n]
  ;; 50/50 split: left and right. Odd extra goes randomly.
  let y0      (min-pycor + 1)
  let left-x  (min-pxcor + 2)
  let right-x (max-pxcor - 2)
  let valid-floors remove skip-floor (range 3 (floors + 1))

  let n-left  floor (n / 2)
  let n-right n - n-left
  if random 2 = 0 [ set n-left n-right set n-right (n - n-left) ]  ;; randomize which side gets the extra when odd

  if n-left > 0 [
    create-students n-left [
      init-student valid-floors
      setxy left-x y0
    ]
  ]
  if n-right > 0 [
    create-students n-right [
      init-student valid-floors
      setxy right-x y0
    ]
  ]
end

to init-student [valid-floors]
  ;; same initialization style as setup-students
  set queue-start-time ticks
  set shape "circle"
  set size 0.8
  set color white

  ;; keep your current energy/time distributions
  set energy random 100
  set time-before-class 120 + random 90

  set desired-floor one-of valid-floors
  set state "queuing"
  set target-elev nobody
  set exit-floor desired-floor
  set stair-floor 1
  set stairs-up-steps 0
end


; --- HELPER ----

to spawn-student
  let left-x min-pxcor
  let right-x max-pxcor
  let bottom-y min-pycor

  create-students 1 [
    set color white
    ifelse (random 2 = 0)
      [ setxy left-x bottom-y ]
      [ setxy right-x bottom-y ]
  ]
end

to mark-finished  ;; student proc
  ifelse late?
    [ set total-late total-late + 1 ]
    [ set total-on-time total-on-time + 1 ]
  output-print (word "Student " who " finished at tick " ticks
    " with energy " energy ", time-before-class " time-before-class
    ", desired-floor " desired-floor ", late? " late? ", state: " state)
  die
end

to update-plot
  set-current-plot "Average Waiting Time and On-time/Late"
  set-current-plot-pen "Avg Wait Time"
  plot avg-waiting-time

  set-current-plot-pen "On-time"
  plot on-time-count

  set-current-plot-pen "Late"
  plot late-count
end
@#$#@#$#@
GRAPHICS-WINDOW
1262
10
1625
554
-1
-1
5.0
1
10
1
1
1
0
0
0
1
-35
35
-53
53
0
0
1
ticks
30.0

SLIDER
16
10
229
43
num-students
num-students
0
200
100.0
1
1
student agents
HORIZONTAL

BUTTON
1128
17
1245
50
start/go button
go
T
1
T
OBSERVER
NIL
NIL
NIL
NIL
1

BUTTON
1159
54
1222
87
NIL
setup
NIL
1
T
OBSERVER
NIL
NIL
NIL
NIL
1

SLIDER
16
49
188
82
num-elevators
num-elevators
0
7
4.0
1
1
elevators
HORIZONTAL

SLIDER
16
86
188
119
elev-max-capacity
elev-max-capacity
0
30
12.0
1
1
NIL
HORIZONTAL

INPUTBOX
14
136
233
196
elevator-id-input
1,2,3,4
1
0
String

INPUTBOX
13
205
232
265
afloors-input
3,5,7,9,11,13,15,17,19
1
0
String

SLIDER
15
275
187
308
energy-up-base
energy-up-base
5
100
100.0
1
1
NIL
HORIZONTAL

SLIDER
16
320
188
353
energy-down-per-floor
energy-down-per-floor
5
15
15.0
1
1
NIL
HORIZONTAL

SLIDER
16
362
188
395
late-stairs-prob
late-stairs-prob
0
1
0.3
0.1
1
NIL
HORIZONTAL

SLIDER
16
407
188
440
time-urgent-threshold
time-urgent-threshold
0
100
100.0
1
1
NIL
HORIZONTAL

SLIDER
14
453
186
486
energy-low-threshold
energy-low-threshold
0
100
100.0
1
1
NIL
HORIZONTAL

SLIDER
15
540
202
573
waiting-patches-per-person
waiting-patches-per-person
2
20
7.0
1
1
NIL
HORIZONTAL

SWITCH
442
54
588
87
spawn-unlimited?
spawn-unlimited?
1
1
-1000

SLIDER
15
496
187
529
waiting-fill-threshold
waiting-fill-threshold
0
100
100.0
1
1
NIL
HORIZONTAL

SLIDER
439
11
611
44
spawn-base-per-tick
spawn-base-per-tick
1
50
8.0
1
1
NIL
HORIZONTAL

SWITCH
442
95
560
128
peak-hours?
peak-hours?
0
1
-1000

SLIDER
440
134
689
167
peak-hours-chance
peak-hours-chance
0.1
1
0.6
0.05
1
NIL
HORIZONTAL

SLIDER
442
172
614
205
peak-hours-bonus
peak-hours-bonus
0
1
0.7
0.05
1
NIL
HORIZONTAL

PLOT
227
401
1247
551
Average Waiting Time and On-time/Late
time (ticks)
varies
0.0
10.0
0.0
10.0
true
true
"" ""
PENS
"Avg Wait Time" 1.0 0 -13345367 true "" "plot avg-waiting-time"
"On-time" 1.0 0 -13840069 true "" "plot on-time-count"
"Late" 1.0 0 -2674135 true "" "plot late-count"

MONITOR
442
247
537
292
avg-waiting-time
avg-waiting-time
17
1
11

MONITOR
442
295
577
340
total on-time students
total-on-time
17
1
11

MONITOR
441
344
555
389
total late students
total-late
17
1
11

TEXTBOX
238
11
388
39
how many students to initially spawn\n
11
0.0
1

TEXTBOX
636
16
786
44
n number of students spawn per tick (after initial set)
11
0.0
1

TEXTBOX
569
97
719
125
chance to have more students spawn at a certain tick
11
0.0
1

@#$#@#$#@
## WHAT IS IT?

(a general understanding of what the model is trying to show or explain)

## HOW IT WORKS

(what rules the agents use to create the overall behavior of the model)

## HOW TO USE IT

(how to use the model, including a description of each of the items in the Interface tab)

## THINGS TO NOTICE

(suggested things for the user to notice while running the model)

## THINGS TO TRY

(suggested things for the user to try to do (move sliders, switches, etc.) with the model)

## EXTENDING THE MODEL

(suggested things to add or change in the Code tab to make the model more complicated, detailed, accurate, etc.)

## NETLOGO FEATURES

(interesting or unusual features of NetLogo that the model uses, particularly in the Code tab; or where workarounds were needed for missing features)

## RELATED MODELS

(models in the NetLogo Models Library and elsewhere which are of related interest)

## CREDITS AND REFERENCES

(a reference to the model's URL on the web if it has one, as well as any other necessary credits, citations, and links)
@#$#@#$#@
default
true
0
Polygon -7500403 true true 150 5 40 250 150 205 260 250

airplane
true
0
Polygon -7500403 true true 150 0 135 15 120 60 120 105 15 165 15 195 120 180 135 240 105 270 120 285 150 270 180 285 210 270 165 240 180 180 285 195 285 165 180 105 180 60 165 15

arrow
true
0
Polygon -7500403 true true 150 0 0 150 105 150 105 293 195 293 195 150 300 150

box
false
0
Polygon -7500403 true true 150 285 285 225 285 75 150 135
Polygon -7500403 true true 150 135 15 75 150 15 285 75
Polygon -7500403 true true 15 75 15 225 150 285 150 135
Line -16777216 false 150 285 150 135
Line -16777216 false 150 135 15 75
Line -16777216 false 150 135 285 75

bug
true
0
Circle -7500403 true true 96 182 108
Circle -7500403 true true 110 127 80
Circle -7500403 true true 110 75 80
Line -7500403 true 150 100 80 30
Line -7500403 true 150 100 220 30

butterfly
true
0
Polygon -7500403 true true 150 165 209 199 225 225 225 255 195 270 165 255 150 240
Polygon -7500403 true true 150 165 89 198 75 225 75 255 105 270 135 255 150 240
Polygon -7500403 true true 139 148 100 105 55 90 25 90 10 105 10 135 25 180 40 195 85 194 139 163
Polygon -7500403 true true 162 150 200 105 245 90 275 90 290 105 290 135 275 180 260 195 215 195 162 165
Polygon -16777216 true false 150 255 135 225 120 150 135 120 150 105 165 120 180 150 165 225
Circle -16777216 true false 135 90 30
Line -16777216 false 150 105 195 60
Line -16777216 false 150 105 105 60

car
false
0
Polygon -7500403 true true 300 180 279 164 261 144 240 135 226 132 213 106 203 84 185 63 159 50 135 50 75 60 0 150 0 165 0 225 300 225 300 180
Circle -16777216 true false 180 180 90
Circle -16777216 true false 30 180 90
Polygon -16777216 true false 162 80 132 78 134 135 209 135 194 105 189 96 180 89
Circle -7500403 true true 47 195 58
Circle -7500403 true true 195 195 58

circle
false
0
Circle -7500403 true true 0 0 300

circle 2
false
0
Circle -7500403 true true 0 0 300
Circle -16777216 true false 30 30 240

cow
false
0
Polygon -7500403 true true 200 193 197 249 179 249 177 196 166 187 140 189 93 191 78 179 72 211 49 209 48 181 37 149 25 120 25 89 45 72 103 84 179 75 198 76 252 64 272 81 293 103 285 121 255 121 242 118 224 167
Polygon -7500403 true true 73 210 86 251 62 249 48 208
Polygon -7500403 true true 25 114 16 195 9 204 23 213 25 200 39 123

cylinder
false
0
Circle -7500403 true true 0 0 300

dot
false
0
Circle -7500403 true true 90 90 120

face happy
false
0
Circle -7500403 true true 8 8 285
Circle -16777216 true false 60 75 60
Circle -16777216 true false 180 75 60
Polygon -16777216 true false 150 255 90 239 62 213 47 191 67 179 90 203 109 218 150 225 192 218 210 203 227 181 251 194 236 217 212 240

face neutral
false
0
Circle -7500403 true true 8 7 285
Circle -16777216 true false 60 75 60
Circle -16777216 true false 180 75 60
Rectangle -16777216 true false 60 195 240 225

face sad
false
0
Circle -7500403 true true 8 8 285
Circle -16777216 true false 60 75 60
Circle -16777216 true false 180 75 60
Polygon -16777216 true false 150 168 90 184 62 210 47 232 67 244 90 220 109 205 150 198 192 205 210 220 227 242 251 229 236 206 212 183

fish
false
0
Polygon -1 true false 44 131 21 87 15 86 0 120 15 150 0 180 13 214 20 212 45 166
Polygon -1 true false 135 195 119 235 95 218 76 210 46 204 60 165
Polygon -1 true false 75 45 83 77 71 103 86 114 166 78 135 60
Polygon -7500403 true true 30 136 151 77 226 81 280 119 292 146 292 160 287 170 270 195 195 210 151 212 30 166
Circle -16777216 true false 215 106 30

flag
false
0
Rectangle -7500403 true true 60 15 75 300
Polygon -7500403 true true 90 150 270 90 90 30
Line -7500403 true 75 135 90 135
Line -7500403 true 75 45 90 45

flower
false
0
Polygon -10899396 true false 135 120 165 165 180 210 180 240 150 300 165 300 195 240 195 195 165 135
Circle -7500403 true true 85 132 38
Circle -7500403 true true 130 147 38
Circle -7500403 true true 192 85 38
Circle -7500403 true true 85 40 38
Circle -7500403 true true 177 40 38
Circle -7500403 true true 177 132 38
Circle -7500403 true true 70 85 38
Circle -7500403 true true 130 25 38
Circle -7500403 true true 96 51 108
Circle -16777216 true false 113 68 74
Polygon -10899396 true false 189 233 219 188 249 173 279 188 234 218
Polygon -10899396 true false 180 255 150 210 105 210 75 240 135 240

house
false
0
Rectangle -7500403 true true 45 120 255 285
Rectangle -16777216 true false 120 210 180 285
Polygon -7500403 true true 15 120 150 15 285 120
Line -16777216 false 30 120 270 120

leaf
false
0
Polygon -7500403 true true 150 210 135 195 120 210 60 210 30 195 60 180 60 165 15 135 30 120 15 105 40 104 45 90 60 90 90 105 105 120 120 120 105 60 120 60 135 30 150 15 165 30 180 60 195 60 180 120 195 120 210 105 240 90 255 90 263 104 285 105 270 120 285 135 240 165 240 180 270 195 240 210 180 210 165 195
Polygon -7500403 true true 135 195 135 240 120 255 105 255 105 285 135 285 165 240 165 195

line
true
0
Line -7500403 true 150 0 150 300

line half
true
0
Line -7500403 true 150 0 150 150

pentagon
false
0
Polygon -7500403 true true 150 15 15 120 60 285 240 285 285 120

person
false
0
Circle -7500403 true true 110 5 80
Polygon -7500403 true true 105 90 120 195 90 285 105 300 135 300 150 225 165 300 195 300 210 285 180 195 195 90
Rectangle -7500403 true true 127 79 172 94
Polygon -7500403 true true 195 90 240 150 225 180 165 105
Polygon -7500403 true true 105 90 60 150 75 180 135 105

plant
false
0
Rectangle -7500403 true true 135 90 165 300
Polygon -7500403 true true 135 255 90 210 45 195 75 255 135 285
Polygon -7500403 true true 165 255 210 210 255 195 225 255 165 285
Polygon -7500403 true true 135 180 90 135 45 120 75 180 135 210
Polygon -7500403 true true 165 180 165 210 225 180 255 120 210 135
Polygon -7500403 true true 135 105 90 60 45 45 75 105 135 135
Polygon -7500403 true true 165 105 165 135 225 105 255 45 210 60
Polygon -7500403 true true 135 90 120 45 150 15 180 45 165 90

sheep
false
15
Circle -1 true true 203 65 88
Circle -1 true true 70 65 162
Circle -1 true true 150 105 120
Polygon -7500403 true false 218 120 240 165 255 165 278 120
Circle -7500403 true false 214 72 67
Rectangle -1 true true 164 223 179 298
Polygon -1 true true 45 285 30 285 30 240 15 195 45 210
Circle -1 true true 3 83 150
Rectangle -1 true true 65 221 80 296
Polygon -1 true true 195 285 210 285 210 240 240 210 195 210
Polygon -7500403 true false 276 85 285 105 302 99 294 83
Polygon -7500403 true false 219 85 210 105 193 99 201 83

square
false
0
Rectangle -7500403 true true 30 30 270 270

square 2
false
0
Rectangle -7500403 true true 30 30 270 270
Rectangle -16777216 true false 60 60 240 240

star
false
0
Polygon -7500403 true true 151 1 185 108 298 108 207 175 242 282 151 216 59 282 94 175 3 108 116 108

target
false
0
Circle -7500403 true true 0 0 300
Circle -16777216 true false 30 30 240
Circle -7500403 true true 60 60 180
Circle -16777216 true false 90 90 120
Circle -7500403 true true 120 120 60

tree
false
0
Circle -7500403 true true 118 3 94
Rectangle -6459832 true false 120 195 180 300
Circle -7500403 true true 65 21 108
Circle -7500403 true true 116 41 127
Circle -7500403 true true 45 90 120
Circle -7500403 true true 104 74 152

triangle
false
0
Polygon -7500403 true true 150 30 15 255 285 255

triangle 2
false
0
Polygon -7500403 true true 150 30 15 255 285 255
Polygon -16777216 true false 151 99 225 223 75 224

truck
false
0
Rectangle -7500403 true true 4 45 195 187
Polygon -7500403 true true 296 193 296 150 259 134 244 104 208 104 207 194
Rectangle -1 true false 195 60 195 105
Polygon -16777216 true false 238 112 252 141 219 141 218 112
Circle -16777216 true false 234 174 42
Rectangle -7500403 true true 181 185 214 194
Circle -16777216 true false 144 174 42
Circle -16777216 true false 24 174 42
Circle -7500403 false true 24 174 42
Circle -7500403 false true 144 174 42
Circle -7500403 false true 234 174 42

turtle
true
0
Polygon -10899396 true false 215 204 240 233 246 254 228 266 215 252 193 210
Polygon -10899396 true false 195 90 225 75 245 75 260 89 269 108 261 124 240 105 225 105 210 105
Polygon -10899396 true false 105 90 75 75 55 75 40 89 31 108 39 124 60 105 75 105 90 105
Polygon -10899396 true false 132 85 134 64 107 51 108 17 150 2 192 18 192 52 169 65 172 87
Polygon -10899396 true false 85 204 60 233 54 254 72 266 85 252 107 210
Polygon -7500403 true true 119 75 179 75 209 101 224 135 220 225 175 261 128 261 81 224 74 135 88 99

wheel
false
0
Circle -7500403 true true 3 3 294
Circle -16777216 true false 30 30 240
Line -7500403 true 150 285 150 15
Line -7500403 true 15 150 285 150
Circle -7500403 true true 120 120 60
Line -7500403 true 216 40 79 269
Line -7500403 true 40 84 269 221
Line -7500403 true 40 216 269 79
Line -7500403 true 84 40 221 269

wolf
false
0
Polygon -16777216 true false 253 133 245 131 245 133
Polygon -7500403 true true 2 194 13 197 30 191 38 193 38 205 20 226 20 257 27 265 38 266 40 260 31 253 31 230 60 206 68 198 75 209 66 228 65 243 82 261 84 268 100 267 103 261 77 239 79 231 100 207 98 196 119 201 143 202 160 195 166 210 172 213 173 238 167 251 160 248 154 265 169 264 178 247 186 240 198 260 200 271 217 271 219 262 207 258 195 230 192 198 210 184 227 164 242 144 259 145 284 151 277 141 293 140 299 134 297 127 273 119 270 105
Polygon -7500403 true true -1 195 14 180 36 166 40 153 53 140 82 131 134 133 159 126 188 115 227 108 236 102 238 98 268 86 269 92 281 87 269 103 269 113

x
false
0
Polygon -7500403 true true 270 75 225 30 30 225 75 270
Polygon -7500403 true true 30 75 75 30 270 225 225 270
@#$#@#$#@
NetLogo 6.4.0
@#$#@#$#@
@#$#@#$#@
@#$#@#$#@
@#$#@#$#@
@#$#@#$#@
default
0.0
-0.2 0 0.0 1.0
0.0 1 1.0 0.0
0.2 0 0.0 1.0
link direction
true
0
Line -7500403 true 150 150 90 180
Line -7500403 true 150 150 210 180
@#$#@#$#@
0
@#$#@#$#@
