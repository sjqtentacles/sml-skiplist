(* skiplist.sml

   A persistent (immutable) probabilistic skip list, exposed as an ordered map.

   Design
   ------
   Every binding has a tower height ("level"), drawn from a geometric
   distribution: starting at 1, we promote while a uniform draw is < p = 0.25 and
   the height is below maxLevel (16). The draws come from the vendored SplitMix64
   PRNG, seeded with a fixed value and advanced functionally on each insert, so
   builds are reproducible and byte-identical across MLton and Poly/ML.

   A pointer-based skip list links the towers that reach level h into an express
   lane. Here a lane is a nested value: the lane at level h lists the towers of
   height exactly h, each with the lane of level h-1 that runs from it to the next
   such tower. A search scans a few towers per level and then descends into one
   run, which gives the usual expected-logarithmic cost. Updates copy only the
   lanes on that path, so the structure is persistent. *)

functor SkipList (O : ORDERED) :> SKIPMAP where type key = O.t =
struct
  type key = O.t

  structure R = Prng.SplitMix64

  val maxLevel = 16

  (* An ascending run of bindings whose heights are at most some level h >= 1.
     `Lane (first, towers)` holds the towers of height exactly h. `first` is the
     run before the first tower and each tower carries the run up to the next
     one, all of level h-1. An empty run is always `Bottom`, at every level. *)
  datatype 'a lane = Bottom
                   | Lane of 'a lane * (key * 'a * 'a lane) list

  (* `top` is the level of `lane`: the largest height present, 0 if empty. *)
  type 'a map = { top : int, lane : 'a lane, count : int, seed : R.state }

  val initialSeed : R.state = R.seed 0wx9E3779B97F4A7C15

  val empty : 'a map = 
    { top = 0, lane = Bottom, count = 0, seed = initialSeed }

  (* Draw a tower height in [1, maxLevel]: start at 1, promote while a uniform
     draw is < 0.25 and we are below maxLevel. Returns the height and the next
     PRNG state. *)
  fun drawHeight seed =
    let
      fun loop (h, s) =
        if h >= maxLevel then (h, s)
        else
          let val (r, s') = R.real01 s
          in if r < 0.25 then loop (h + 1, s') else (h, s') end
    in
      loop (1, seed)
    end

  fun size ({ count, ... } : 'a map) = count

  fun toList ({ lane, ... } : 'a map) =
    let
      fun addRun (Bottom, acc) = acc
        | addRun (Lane (first, towers), acc) =
            addRun (first, List.foldr addTower acc towers)
      and addTower ((k, v, run), acc) = (k, v) :: addRun (run, acc)
    in
      addRun (lane, [])
    end

  fun find ({ lane, ... } : 'a map) k =
    let
      fun search Bottom = NONE
        | search (Lane (first, towers)) = scan (first, towers)
      (* k is beyond every tower before `run` *)
      and scan (run, []) = search run
        | scan (run, (k', v, run') :: rest) =
            (case O.compare (k, k') of
               LESS    => search run
             | EQUAL   => SOME v
             | GREATER => scan (run', rest))
    in
      search lane
    end

  fun min ({ lane, ... } : 'a map) =
    let
      fun first Bottom = NONE
        | first (Lane (run, towers)) =
            (case (first run, towers) of
               (NONE, (k, v, _) :: _) => SOME (k, v)
             | (found, _) => found)
    in
      first lane
    end

  fun max ({ lane, ... } : 'a map) =
    let
      fun last Bottom = NONE
        | last (Lane (run, [])) = last run
        | last (Lane (_, towers)) =
            let val (k, v, run) = List.last towers
            in case last run of NONE => SOME (k, v) | found => found end
    in
      last lane
    end

  fun mkLane (Bottom, []) = Bottom
    | mkLane parts = Lane parts

  fun parts Bottom = (Bottom, [])
    | parts (Lane ps) = ps

  (* Rebuild the lane whose parts are given, with `miss (run, rest)` in place of
     the run that k falls into and the towers after it. If k itself is a tower,
     `hit (run, tower, rest)` replaces the run before it, it and the rest. *)
  fun edit k { miss, hit } (run, towers) =
    let
      fun go (run, []) = miss (run, [])
        | go (run, (tower as (k', v', run')) :: rest) =
            (case O.compare (k, k') of
               LESS    => miss (run, tower :: rest)
             | EQUAL   => hit (run, tower, rest)
             | GREATER =>
                 let val (run'', rest'') = go (run', rest)
                 in (run, (k', v', run'') :: rest'') end)
    in
      go (run, towers)
    end

  (* Split a run at a key that is not in it. *)
  fun split _ Bottom = (Bottom, Bottom)
    | split k (Lane (run, towers)) =
        let
          fun go (run, towers) =
            let
              fun here () =
                let val (a, b) = split k run
                in ((a, []), (b, towers)) end
            in
              case towers of
                  [] => here ()
                | (k', v', run') :: rest =>
                    (case O.compare (k, k') of
                       GREATER =>
                         let val ((a, before'), right) = go (run', rest)
                         in ((run, (k', v', a) :: before'), right) end
                     | _ => here ())
            end
          val (left, right) = go (run, towers)
        in
          (mkLane left, mkLane right)
        end

  (* Join two runs of the same level; every key of the first is smaller. *)
  fun join (Bottom, b) = b
    | join (a, Bottom) = a
    | join (Lane (run, towers), Lane (run', towers')) =
        let
          fun go (run, []) = (join (run, run'), towers')
            | go (run, (k, v, next) :: rest) =
                let val (next', rest') = go (next, rest)
                in (run, (k, v, next') :: rest') end
        in
          Lane (go (run, towers))
        end

  fun insert (m as { top, lane, count, seed } : 'a map) k v =
    case find m k of
        SOME _ =>
          (* Overwrite: keep the tower height and do not consume a draw. *)
          let
            fun replace lane =
              mkLane (edit k { miss = fn (run, rest) => (replace run, rest)
                             , hit = fn (run, (_, _, run'), rest) =>
                                       (run, (k, v, run') :: rest) }
                           (parts lane))
          in
            { top = top, lane = replace lane, count = count, seed = seed }
          end
      | NONE =>
          let
            val (h, seed') = drawHeight seed
            fun raiseTo (level, lane) =
              if level >= h then lane
              else raiseTo (level + 1, mkLane (lane, []))
            (* `lane` has this level, which is at least h *)
            fun put level lane =
              Lane (edit k
                { miss = fn (run, rest) =>
                    if level = h
                    then let val (a, b) = split k run in (a, (k, v, b) :: rest) end
                    else (put (level - 1) run, rest)
                , hit = fn (run, tower, rest) => (run, tower :: rest) }  (* absent *)
                (parts lane))
            val top' = Int.max (top, h)
          in
            { top = top', lane = put top' (raiseTo (top, lane))
            , count = count + 1, seed = seed' }
          end

  fun delete (m as { top, lane, count, seed } : 'a map) k =
    case find m k of
        NONE => m
      | SOME _ =>
          let
            fun remove lane =
              mkLane (edit k { miss = fn (run, rest) => (remove run, rest)
                             , hit = fn (run, (_, _, run'), rest) =>
                                       (join (run, run'), rest) }
                           (parts lane))
            (* drop top lanes that have no tower left *)
            fun lower (_, Bottom) = (0, Bottom)
              | lower (level, Lane (run, [])) = lower (level - 1, run)
              | lower top = top
            val (top', lane') = lower (top, remove lane)
          in
            { top = top', lane = lane', count = count - 1, seed = seed }
          end
end
