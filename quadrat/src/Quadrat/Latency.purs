-- | **The Calibration page's Latency tab: measure an audio device's round
-- | trip, and keep it.**
-- |
-- | A sound takes some samples to go out of a device and come back in,
-- | beyond what the buffers account for. The looper subtracts that figure
-- | (the residual) when it places an overdub, and a wrong one puts every
-- | overdub late or early by the difference, with nothing in the sound to
-- | say so.
-- |
-- | Nothing here names an interface. The devices are whatever the system
-- | offers, and the looper says which one it has open and which figure it is
-- | using.
-- |
-- | **A measurement is of a path: one socket to another, through the device
-- | that was opened.** The same two sockets read differently opened alone and
-- | opened as part of an aggregate (275 against 592 samples on this rig,
-- | 2026-11-15), because an aggregate resamples every member but its clock.
-- | So the page asks for sockets, by the interface's own names for them, and
-- | shows the device they are reached through as a second matter, with what
-- | the system is doing to each interface in it.
-- |
-- | The measuring, the judging and the keeping are the server's
-- | (`/api/latency`, over `itajara/daemon/scripts/latency.mjs`); this is the
-- | page for them.
-- |
-- | Polymorphic in the state, as `Quadrat.Calibrate` is: the page's owner
-- | carries one field, `calLatency`.
module Quadrat.Latency
  ( State
  , Seen
  , Device
  , Interface
  , Socket
  , Kept
  , Run
  , Step
  , Msg(..)
  , initial
  , handle
  , view
  ) where

import Prelude

import Control.Promise (Promise, toAffE)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmpty
import Data.Int as Int
import Data.Maybe (Maybe(..), maybe)
import Data.Number.Format (fixed, toStringWith)
import Data.String as String
import Effect (Effect)
import Effect.Aff (Milliseconds(..), delay)
import Effect.Aff.Class (class MonadAff, liftAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP

-- | Something a cable plugs into: a member of an aggregate, or a device that
-- | is not one (`alone`).
type Interface =
  { name :: String
  , maker :: String
  -- | `usb`, `built-in`, `virtual`, `aggregate`, as the system says.
  , transport :: String
  , inputs :: Int
  , outputs :: Int
  -- | Configured into the aggregate and not switched on.
  , absent :: Boolean
  -- | The aggregate takes its clock from this one.
  , clock :: Boolean
  -- | The system resamples this one to follow the clock.
  , resampled :: Boolean
  , alone :: Boolean
  -- | The round trip it claims for itself, in samples. A claim, shown beside
  -- | the measurement, never used in place of one.
  , reported :: Number
  }

-- | One input or output. `channel` is its place in the device that is
-- | opened, counted from zero, which is what a measurement is asked for by;
-- | the rest is how a person finds it.
type Socket =
  { channel :: Int
  , interface :: String
  , number :: Int
  -- | The interface's own name for it; empty if it has none.
  , own :: String
  }

-- | A kept measurement, with its two ends in words (`input` is empty when
-- | the record does not say).
type Kept =
  { hash :: String
  , measuredAt :: String
  , residualSamples :: Number
  , residualMs :: Number
  , slopeBuffers :: Number
  , out :: String
  , input :: String
  -- | The audio programs running when it was measured, and whether those
  -- | are the ones running now: the residual moves when another program
  -- | opens the device.
  , clients :: Array String
  , sameClients :: Boolean
  }

type Device =
  { name :: String
  , inputs :: Int
  , outputs :: Int
  , transport :: String
  -- | Whether the looper has this one open.
  , engine :: Boolean
  , interfaces :: Array Interface
  , outs :: Array Socket
  , ins :: Array Socket
  -- | Newest first.
  , records :: Array Kept
  }

-- | One buffer size's reading, as the measurement goes.
type Step =
  { buffer :: Int
  , heard :: Boolean
  -- | The input it came back on, in words.
  , on :: String
  , samples :: Number
  , spreadMs :: Number
  , why :: String
  }

type Run =
  { device :: String
  , out :: String
  -- | The input asked for; empty when every input was listened to.
  , input :: String
  , running :: Boolean
  , steps :: Array Step
  -- | Whether it ran to a result; the three figures mean nothing until then.
  , finished :: Boolean
  , residualSamples :: Number
  , residualMs :: Number
  , slopeBuffers :: Number
  -- | Why the result should not be kept. None: it may be.
  , problems :: Array String
  , error :: String
  -- | The hash it was kept under, once it has been, and what that changed.
  , kept :: String
  , said :: String
  }

-- | Everything the server says in one answer.
type Seen =
  { ok :: Boolean
  , trouble :: String
  , clientsNow :: Array String
  , devices :: Array Device
  -- | The judgement of the looper's device, as one sentence.
  , check :: String
  , hasEngine :: Boolean
  , engine :: { device :: String, samples :: Number, from :: String }
  , hasRun :: Boolean
  , run :: Run
  }

type State =
  { seen :: Maybe Seen
  -- | The device the sockets are reached through: the one that is opened.
  -- | The looper's, until another is chosen.
  , through :: String
  -- | The two ends, as channels of that device. No output is chosen for the
  -- | person. No input chosen means every input is listened to and the
  -- | loudest taken, which finds a cable whose far end is unknown.
  , out :: Maybe Int
  , input :: Maybe Int
  , said :: String
  -- | Whether a loop is already reading the measurement as it goes.
  , watching :: Boolean
  }

initial :: State
initial = { seen: Nothing, through: "", out: Nothing, input: Nothing, said: "", watching: false }

data Msg
  = Refresh
  | ChooseThrough String
  | ChooseOut String
  | ChooseIn String
  | Measure
  | Stop
  | Keep
  | RestartLooper

foreign import seenImpl :: Effect (Promise Seen)
foreign import postImpl :: String -> String -> Effect (Promise { ok :: Boolean, error :: String })

handle
  :: forall r act slots output m
   . MonadAff m
  => Msg
  -> H.HalogenM { calLatency :: State | r } act slots output m Unit
handle = case _ of
  Refresh -> do
    refresh
    st <- H.gets _.calLatency
    when (maybe false (\seen -> seen.hasRun && seen.run.running) st.seen && not st.watching) watch

  -- The channels belong to the device, so another device is other sockets.
  ChooseThrough name -> change _ { through = name, out = Nothing, input = Nothing, said = "" }

  ChooseOut chosen -> change _ { out = Int.fromString chosen, said = "" }

  ChooseIn chosen -> change _ { input = Int.fromString chosen, said = "" }

  Measure -> do
    st <- H.gets _.calLatency
    case st.out of
      Nothing -> change _ { said = "choose the output the cable is in" }
      Just out -> do
        answer <- liftAff $ toAffE $ postImpl "/api/latency/measure"
          ( "{\"device\":" <> show st.through <> ",\"out\":" <> show out
              <> maybe "" (\input -> ",\"in\":" <> show input) st.input
              <> "}"
          )
        if answer.ok then do
          change _ { said = "" }
          refresh
          watch
        else change _ { said = answer.error }

  Stop -> do
    _ <- liftAff $ toAffE $ postImpl "/api/latency/stop" "{}"
    refresh

  Keep -> do
    answer <- liftAff $ toAffE $ postImpl "/api/latency/keep" "{}"
    change _ { said = if answer.ok then "" else answer.error }
    refresh

  RestartLooper -> do
    change _ { said = "restarting the looper\x2026" }
    answer <- liftAff $ toAffE $ postImpl "/api/latency/restart-looper" "{}"
    -- The engine answers a moment after its port does.
    liftAff $ delay (Milliseconds 1500.0)
    change _ { said = if answer.ok then "" else answer.error }
    refresh
  where
  change f = H.modify_ \st -> st { calLatency = f st.calLatency }

  refresh = do
    seen <- liftAff (toAffE seenImpl)
    change \st -> st
      { seen = Just seen
      -- Until one is chosen, the device is the one the looper has open.
      , through = if st.through == "" && seen.hasEngine then seen.engine.device else st.through
      }

  -- Read the measurement as it goes, until it ends.
  watch = do
    change _ { watching = true }
    let
      again = do
        liftAff $ delay (Milliseconds 400.0)
        refresh
        seen <- H.gets _.calLatency.seen
        when (maybe false (\latest -> latest.hasRun && latest.run.running) seen) again
    again
    change _ { watching = false }

-- ── The page ───────────────────────────────────────────────────────────────

cls :: forall r i. String -> HP.IProp (class :: String | r) i
cls = HP.class_ <<< HH.ClassName

show1 :: Number -> String
show1 = toStringWith (fixed 1)

show2 :: Number -> String
show2 = toStringWith (fixed 2)

whole :: Number -> String
whole = toStringWith (fixed 0)

-- | A socket in full: the interface and its number there, as records say
-- | it, then the interface's own name for it where it has one. In full even
-- | under a heading, because a closed menu shows the choice without one.
socketOwn :: Boolean -> Socket -> String
socketOwn isInput socket =
  socket.interface <> (if isInput then " in " else " out ") <> show socket.number
    <> (if String.trim socket.own == "" || String.trim socket.own == show socket.number then "" else " (" <> String.trim socket.own <> ")")

-- | What the system is doing to an interface, in the words the page uses.
role :: Interface -> String
role interface =
  if interface.absent then "not switched on"
  else if interface.alone then ""
  else if interface.clock then "the clock"
  else if interface.resampled then "resampled to the clock"
  else "not resampled"

kind :: String -> String
kind = case _ of
  "usb" -> "USB"
  "built-in" -> "built in"
  "virtual" -> "virtual"
  "aggregate" -> "aggregate"
  other -> other

-- | The main column and the side column of the tab.
view :: forall w act. (Msg -> act) -> State -> { main :: Array (HH.HTML w act), side :: Array (HH.HTML w act) }
view wrap st = case st.seen of
  Nothing -> { main: [ HH.p [ cls "q-calibrate-said" ] [ HH.text "asking what audio devices are here\x2026" ] ], side: about }
  Just seen | not seen.ok -> { main: [ HH.p [ cls "q-calibrate-said" ] [ HH.text seen.trouble ] ], side: about }
  Just seen -> { main: [ inForce seen, measuring seen, progress seen, made seen, records seen ], side: about }
  where
  chosen seen = Array.find (\device -> device.name == st.through) seen.devices

  running seen = seen.hasRun && seen.run.running

  looperDevice seen = Array.find _.engine seen.devices

  -- | What the looper is using, which is the fact that matters: a record
  -- | it did not take is not a calibration.
  inForce seen =
    HH.section [ cls "q-latency-force" ]
      ( if not seen.hasEngine then [ HH.p_ [ HH.text "The looper is not running, so no figure is in force." ] ]
        else
          [ HH.p [ cls "q-latency-figure" ]
              [ HH.text (whole seen.engine.samples), HH.span [ cls "q-calibrate-cents" ] [ HH.text " samples" ] ]
          , HH.p_ [ HH.text ("The looper has " <> seen.engine.device <> " open and is using " <> whole seen.engine.samples <> " samples, from " <> seen.engine.from <> "." <> (if measured seen then "" else " This device has never been measured.")) ]
          ]
            <> (if needsRestart seen then [] else maybe [] (\newest -> [ HH.p_ [ HH.text ("That was measured from " <> newest.out <> (if newest.input == "" then "" else " to " <> newest.input) <> ".") ] ]) (newestFor seen))
            -- A device never measured has nothing more to say than the
            -- sentence above.
            <> (if measured seen then [ HH.p [ cls (if needsRestart seen then "q-calibrate-said" else "q-latency-check") ] [ HH.text seen.check ] ] else [])
            <>
              if needsRestart seen then
                [ HH.button
                    [ cls "q-pill q-calibrate-declare", HP.title "the looper reads the figure when it starts; its loops are lost", HP.disabled (running seen)
                    , HE.onClick \_ -> wrap RestartLooper
                    ]
                    [ HH.text "Restart the looper to take the record (its loops are lost)" ]
                ]
              else []
      )

  newestFor seen = looperDevice seen >>= \device -> Array.head device.records

  -- | Whether the looper's device has a record at all.
  measured seen = maybe false (\device -> not (Array.null device.records)) (looperDevice seen)

  -- | The newest record for the looper's device is not what the looper is
  -- | using.
  needsRestart seen = seen.hasEngine && case newestFor seen of
    Just newest -> Int.round newest.residualSamples /= Int.round seen.engine.samples
    Nothing -> false

  -- | The sockets of one direction, under their interfaces.
  socketOptions isInput picked sockets =
    Array.groupBy (\one other -> one.interface == other.interface) sockets <#> \group ->
      HH.optgroup [ HP.attr (HH.AttrName "label") (NonEmpty.head group).interface ]
        ( NonEmpty.toArray group <#> \socket ->
            HH.option [ HP.value (show socket.channel), HP.selected (picked == Just socket.channel) ] [ HH.text (socketOwn isInput socket) ]
        )

  -- | The devices that can be measured through, hardware before loopbacks.
  throughOptions seen =
    let
      able = Array.filter (\device -> device.inputs > 0 && device.outputs > 0) seen.devices
      option device =
        HH.option [ HP.value device.name, HP.selected (device.name == st.through) ]
          [ HH.text (String.trim device.name <> (if device.engine then " (what the looper opens)" else if device.transport == "aggregate" then " (aggregate)" else "")) ]
      group label devices = if Array.null devices then [] else [ HH.optgroup [ HP.attr (HH.AttrName "label") label ] (map option devices) ]
    in
      group "Hardware" (Array.filter (\device -> device.transport /= "virtual") able)
        <> group "Virtual: no round trip to measure" (Array.filter (\device -> device.transport == "virtual") able)

  measuring seen =
    HH.section [ cls "q-calibrate-controls" ]
      [ HH.p [ cls "q-latency-sentence" ]
          [ HH.text "Measure from "
          , HH.select [ cls "q-slot", HP.disabled (running seen), HE.onValueChange (wrap <<< ChooseOut) ]
              ( [ HH.option [ HP.value "", HP.selected (st.out == Nothing) ] [ HH.text "an output" ] ]
                  <> maybe [] (\device -> socketOptions false st.out device.outs) (chosen seen)
              )
          , HH.text " to "
          , HH.select [ cls "q-slot", HP.disabled (running seen), HE.onValueChange (wrap <<< ChooseIn) ]
              ( [ HH.option [ HP.value "", HP.selected (st.input == Nothing) ] [ HH.text "whichever input hears it" ] ]
                  <> maybe [] (\device -> socketOptions true st.input device.ins) (chosen seen)
              )
          , HH.text "."
          ]
      , HH.p [ cls "q-latency-through" ]
          [ HH.text "Through "
          , HH.select [ cls "q-slot is-small", HP.disabled (running seen), HE.onValueChange (wrap <<< ChooseThrough) ]
              ( [ HH.option [ HP.value "", HP.selected (st.through == "") ] [ HH.text "\x2014" ] ] <> throughOptions seen )
          , HH.text (if maybe false _.engine (chosen seen) then ", so the figure is the one the looper needs." else ".")
          ]
      , HH.p [ cls "q-latency-check" ]
          [ HH.text "Patch a cable between the two sockets. It clicks on the output for about half a minute." ]
      , case endsResampled seen of
          [] -> HH.text ""
          names -> HH.p [ cls "q-latency-check" ]
            [ HH.text (String.joinWith " and " names <> (if Array.length names == 1 then " is" else " are") <> " resampled to follow " <> clockName seen <> ", which adds to the round trip. The figure is true of this path through this device, and of no other.") ]
      , HH.div [ cls "q-calibrate-acts" ]
          [ if running seen then HH.button [ cls "q-pill", HE.onClick \_ -> wrap Stop ] [ HH.text "Stop" ]
            else HH.button [ cls "q-pill", HP.disabled (st.through == "" || st.out == Nothing), HE.onClick \_ -> wrap Measure ] [ HH.text "Measure" ]
          ]
      , if st.said == "" then HH.text "" else HH.p [ cls "q-calibrate-said" ] [ HH.text st.said ]
      ]

  -- | Whose clock the chosen device runs on.
  clockName seen = maybe "the clock" (\interface -> interface.name <> "\x2019s clock") (chosen seen >>= \device -> Array.find _.clock device.interfaces)

  -- | The interfaces at the chosen ends that the system is resampling.
  endsResampled seen = case chosen seen of
    Nothing -> []
    Just device ->
      let
        at sockets picked = picked >>= \channel -> Array.find (\socket -> socket.channel == channel) sockets <#> _.interface
        ends = Array.nub (Array.catMaybes [ at device.outs st.out, at device.ins st.input ])
      in
        Array.filter (\name -> maybe false _.resampled (Array.find (\interface -> interface.name == name) device.interfaces)) ends

  progress seen =
    if not seen.hasRun then HH.text ""
    else
      let
        run = seen.run
      in
        HH.section [ cls "q-latency-run" ]
          [ HH.h3 [ cls "q-latency-heading" ]
              [ HH.text (run.out <> (if run.input == "" then "" else " to " <> run.input) <> ", through " <> String.trim run.device <> (if run.running then ": measuring\x2026" else "")) ]
          , HH.table [ cls "q-calibrate-steps" ]
              [ HH.thead_ [ HH.tr_ (map (\heading -> HH.th_ [ HH.text heading ]) [ "buffer", "heard on", "samples", "spread, ms" ]) ]
              , HH.tbody_
                  ( run.steps <#> \step ->
                      if step.heard then
                        HH.tr [ cls (if step.spreadMs > 0.5 then "is-suspect" else "") ]
                          [ HH.td_ [ HH.text (show step.buffer) ], HH.td_ [ HH.text step.on ]
                          , HH.td_ [ HH.text (show1 step.samples) ], HH.td_ [ HH.text (toStringWith (fixed 3) step.spreadMs) ]
                          ]
                      else
                        HH.tr [ cls "is-suspect" ]
                          [ HH.td_ [ HH.text (show step.buffer) ], HH.td [ HP.colSpan 3, cls "q-latency-why" ] [ HH.text step.why ] ]
                  )
              ]
          , if run.error /= "" then HH.p [ cls "q-calibrate-said" ] [ HH.text ("No result: " <> run.error <> ". Is the cable in?") ]
            else if not run.finished then HH.text ""
            else
              HH.div [ cls "q-latency-result" ]
                ( [ HH.p [ cls "q-latency-figure" ] [ HH.text (whole run.residualSamples), HH.span [ cls "q-calibrate-cents" ] [ HH.text " samples" ] ]
                  , HH.p_ [ HH.text (show2 run.residualMs <> " ms, with a slope of " <> show2 run.slopeBuffers <> " buffers. Two buffers is the bookkeeping this measurement expects; the residual is what is left.") ]
                  ]
                    <>
                      if run.kept /= "" then [ HH.p [ cls "q-calibrate-said" ] [ HH.text run.said ] ]
                      else case Array.head run.problems of
                        Just problem -> [ HH.p [ cls "q-calibrate-said" ] [ HH.text ("Not fit to keep: " <> problem <> ".") ] ]
                        Nothing ->
                          [ HH.div [ cls "q-calibrate-acts" ]
                              [ HH.button [ cls "q-pill", HP.title "store the record, and give it to the looper if this is its device", HE.onClick \_ -> wrap Keep ] [ HH.text "Keep" ] ]
                          ]
                )
          ]

  -- | What the chosen device is: its interfaces, and what the system is
  -- | doing to each.
  made seen = case chosen seen of
    Nothing -> HH.text ""
    Just device ->
      let
        aggregate = device.transport == "aggregate"
      in
        HH.section [ cls "q-latency-run" ]
          [ HH.h3 [ cls "q-latency-heading" ] [ HH.text (if aggregate then String.trim device.name <> " is made of" else "The interface") ]
          , HH.table [ cls "q-calibrate-steps q-latency-interfaces" ]
              [ HH.thead_ [ HH.tr_ (map (\heading -> HH.th_ [ HH.text heading ]) ([ "interface", "maker", "kind" ] <> (if aggregate then [ "clock" ] else []) <> [ "in", "out", "claims, samples" ])) ]
              , HH.tbody_
                  ( device.interfaces <#> \interface ->
                      HH.tr [ cls (if interface.absent then "is-suspect" else "") ]
                        ( [ HH.td_ [ HH.text interface.name ], HH.td_ [ HH.text interface.maker ], HH.td_ [ HH.text (kind interface.transport) ] ]
                            <> (if aggregate then [ HH.td_ [ HH.text (role interface) ] ] else [])
                            <>
                              [ HH.td [ cls "is-number" ] [ HH.text (show interface.inputs) ]
                              , HH.td [ cls "is-number" ] [ HH.text (show interface.outputs) ]
                              , HH.td [ cls "is-number" ] [ HH.text (if interface.inputs > 0 && interface.outputs > 0 && interface.reported > 0.0 then whole interface.reported else "") ]
                              ]
                        )
                  )
              ]
          , HH.p [ cls "q-latency-check" ]
              [ HH.text
                  ( "The last column is the round trip an interface reports for itself, opened alone. It is shown to compare with a measurement, and is not used."
                      <> (if aggregate then " An aggregate runs on one member\x2019s clock and resamples the others to follow it." else "")
                  )
              ]
          ]

  records seen = case chosen seen of
    Nothing -> HH.text ""
    Just device ->
      HH.section [ cls "q-latency-run" ]
        [ HH.h3 [ cls "q-latency-heading" ] [ HH.text ("On record through " <> String.trim device.name) ]
        , if Array.null device.records then HH.p [ cls "q-latency-check" ] [ HH.text "Never measured." ]
          else
            HH.table [ cls "q-calibrate-steps q-latency-records" ]
              [ HH.thead_ [ HH.tr_ (map (\heading -> HH.th_ [ HH.text heading ]) [ "measured", "samples", "ms", "from", "to", "programs running then" ]) ]
              , HH.tbody_
                  ( device.records <#> \kept ->
                      HH.tr_
                        [ HH.td_ [ HH.text (String.replace (String.Pattern "T") (String.Replacement " ") (String.take 16 kept.measuredAt)) ]
                        , HH.td_ [ HH.text (whole kept.residualSamples) ]
                        , HH.td_ [ HH.text (show2 kept.residualMs) ]
                        , HH.td_ [ HH.text kept.out ]
                        , HH.td_ [ HH.text kept.input ]
                        , HH.td [ cls "q-latency-why" ]
                            [ HH.text (String.joinWith ", " kept.clients <> (if kept.sameClients then "" else " (not the ones running now)")) ]
                        ]
                  )
              ]
        , HH.p [ cls "q-latency-check" ] [ HH.text ("Running now: " <> String.joinWith ", " seen.clientsNow <> ".") ]
        ]

  about =
    [ HH.div [ cls "q-calibrate-about" ]
        [ HH.p_ [ HH.text "The residual is the samples a sound takes to leave one socket and come back on another, beyond what the buffers account for. The looper subtracts it when it places an overdub." ]
        , HH.p_ [ HH.text "A measurement is of a path: two sockets, and the device they are reached through. The same sockets give a different figure through an aggregate than opened alone, because an aggregate resamples every interface but its clock." ]
        , HH.p_ [ HH.text "So measure the sockets the looper plays and records on, through the device the looper opens. It takes the newest record for that device when it starts." ]
        , HH.p_ [ HH.text "The figure also moves when another audio program opens the device, so each record lists the programs that were running. If they differ from the ones running now, measure again." ]
        ]
    ]
