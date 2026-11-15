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
-- | offers, the looper says which one it has open and which figure it is
-- | using, and a record belongs to the device it was measured on. The
-- | measuring, the judging and the keeping are the server's
-- | (`/api/latency`, over `itajara/daemon/scripts/latency.mjs`); this is the
-- | page for them.
-- |
-- | Polymorphic in the state, as `Quadrat.Calibrate` is: the page's owner
-- | carries one field, `calLatency`.
module Quadrat.Latency
  ( State
  , Seen
  , Device
  , Member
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

-- | One device of an aggregate, and where its channels landed in it
-- | (one-based).
type Member =
  { name :: String
  , inputs :: Int
  , firstInput :: Int
  , outputs :: Int
  , firstOutput :: Int
  , absent :: Boolean
  }

-- | A kept measurement. `out` and `heardOn` are channels of the device,
-- | counted from zero; `heardOn` is -1 when the record does not say.
type Kept =
  { hash :: String
  , measuredAt :: String
  , residualSamples :: Number
  , residualMs :: Number
  , slopeBuffers :: Number
  , out :: Int
  , heardOn :: Int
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
  -- | Whether the looper has this one open.
  , engine :: Boolean
  , members :: Array Member
  -- | Newest first.
  , records :: Array Kept
  }

-- | One buffer size's reading, as the measurement goes.
type Step =
  { buffer :: Int
  , heard :: Boolean
  , channel :: Int
  , samples :: Number
  , spreadMs :: Number
  , why :: String
  }

type Run =
  { device :: String
  , out :: Int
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
  -- | The device and the output chosen for measuring. No output is chosen
  -- | for the person: on an aggregate the first output may be another
  -- | interface altogether.
  , device :: String
  , out :: Maybe Int
  , said :: String
  -- | Whether a loop is already reading the measurement as it goes.
  , watching :: Boolean
  }

initial :: State
initial = { seen: Nothing, device: "", out: Nothing, said: "", watching: false }

data Msg
  = Refresh
  | ChooseDevice String
  | ChooseOut String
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

  ChooseDevice name -> change _ { device = name, out = Nothing, said = "" }

  ChooseOut chosen -> change _ { out = Int.fromString chosen, said = "" }

  Measure -> do
    st <- H.gets _.calLatency
    case st.out of
      Nothing -> change _ { said = "choose the output the cable is in" }
      Just out -> do
        answer <- liftAff $ toAffE $ postImpl "/api/latency/measure"
          ("{\"device\":" <> show st.device <> ",\"out\":" <> show out <> "}")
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
      -- The first device offered is the one the looper has open.
      , device = if st.device == "" && seen.hasEngine then seen.engine.device else st.device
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

-- | A channel of a device, as a person would find it: on an aggregate, the
-- | member it belongs to and its number there. `channel` counts from zero.
channelName :: Boolean -> Device -> Int -> String
channelName isInput device channel =
  let
    number = channel + 1
    owner = Array.find
      ( \member ->
          let
            first = if isInput then member.firstInput else member.firstOutput
            count = if isInput then member.inputs else member.outputs
          in
            not member.absent && number >= first && number < first + count
      )
      device.members
  in
    case owner of
      Just member -> String.trim member.name <> " " <> show (number - (if isInput then member.firstInput else member.firstOutput) + 1)
      Nothing -> show number

-- | The main column and the side column of the tab.
view :: forall w act. (Msg -> act) -> State -> { main :: Array (HH.HTML w act), side :: Array (HH.HTML w act) }
view wrap st = case st.seen of
  Nothing -> { main: [ HH.p [ cls "q-calibrate-said" ] [ HH.text "asking what audio devices are here\x2026" ] ], side: about }
  Just seen | not seen.ok -> { main: [ HH.p [ cls "q-calibrate-said" ] [ HH.text seen.trouble ] ], side: about }
  Just seen -> { main: [ inForce seen, measuring seen, progress seen, records seen ], side: about }
  where
  chosen seen = Array.find (\device -> device.name == st.device) seen.devices

  running seen = seen.hasRun && seen.run.running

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

  -- | Whether the looper's device has a record at all.
  measured seen = maybe false (\device -> not (Array.null device.records)) (Array.find _.engine seen.devices)

  -- | The newest record for the looper's device is not what the looper is
  -- | using.
  needsRestart seen = seen.hasEngine && case Array.find _.engine seen.devices >>= \device -> Array.head device.records of
    Just newest -> Int.round newest.residualSamples /= Int.round seen.engine.samples
    Nothing -> false

  measuring seen =
    HH.section [ cls "q-calibrate-controls" ]
      [ HH.p [ cls "q-latency-sentence" ]
          [ HH.text "Measure "
          , HH.select [ cls "q-slot", HP.disabled (running seen), HE.onValueChange (wrap <<< ChooseDevice) ]
              ( [ HH.option [ HP.value "", HP.selected (st.device == "") ] [ HH.text "\x2014" ] ]
                  <> (Array.filter (\device -> device.inputs > 0 && device.outputs > 0) seen.devices <#> \device ->
                    HH.option [ HP.value device.name, HP.selected (device.name == st.device) ]
                      [ HH.text (String.trim device.name <> (if device.engine then " (the looper's)" else "")) ])
              )
          , HH.text " from output "
          , HH.select [ cls "q-slot", HP.disabled (running seen), HE.onValueChange (wrap <<< ChooseOut) ]
              ( [ HH.option [ HP.value "", HP.selected (st.out == Nothing) ] [ HH.text "\x2014" ] ]
                  <> case chosen seen of
                    Nothing -> []
                    Just device -> Array.range 0 (device.outputs - 1) <#> \channel ->
                      HH.option [ HP.value (show channel), HP.selected (st.out == Just channel) ] [ HH.text (channelName false device channel) ]
              )
          , HH.text "."
          ]
      , HH.p [ cls "q-latency-check" ]
          [ HH.text "Patch a cable from that output to any input of the same device. Every input is listened to, and the loudest is taken. It clicks on that output for about half a minute." ]
      , HH.div [ cls "q-calibrate-acts" ]
          [ if running seen then HH.button [ cls "q-pill", HE.onClick \_ -> wrap Stop ] [ HH.text "Stop" ]
            else HH.button [ cls "q-pill", HP.disabled (st.device == "" || st.out == Nothing), HE.onClick \_ -> wrap Measure ] [ HH.text "Measure" ]
          ]
      , if st.said == "" then HH.text "" else HH.p [ cls "q-calibrate-said" ] [ HH.text st.said ]
      ]

  progress seen =
    if not seen.hasRun then HH.text ""
    else
      let
        run = seen.run
        device = Array.find (\candidate -> candidate.name == run.device) seen.devices
        heardOn channel = maybe (show (channel + 1)) (\found -> channelName true found channel) device
        outName = maybe (show (run.out + 1)) (\found -> channelName false found run.out) device
      in
        HH.section [ cls "q-latency-run" ]
          [ HH.h3 [ cls "q-latency-heading" ]
              [ HH.text (String.trim run.device <> ", output " <> outName <> (if run.running then ": measuring\x2026" else "")) ]
          , HH.table [ cls "q-calibrate-steps" ]
              [ HH.thead_ [ HH.tr_ (map (\heading -> HH.th_ [ HH.text heading ]) [ "buffer", "heard on input", "samples", "spread, ms" ]) ]
              , HH.tbody_
                  ( run.steps <#> \step ->
                      if step.heard then
                        HH.tr [ cls (if step.spreadMs > 0.5 then "is-suspect" else "") ]
                          [ HH.td_ [ HH.text (show step.buffer) ], HH.td_ [ HH.text (heardOn step.channel) ]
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

  records seen = case chosen seen of
    Nothing -> HH.text ""
    Just device ->
      HH.section [ cls "q-latency-run" ]
        [ HH.h3 [ cls "q-latency-heading" ] [ HH.text ("On record for " <> String.trim device.name) ]
        , if Array.null device.records then HH.p [ cls "q-latency-check" ] [ HH.text "Never measured." ]
          else
            HH.table [ cls "q-calibrate-steps q-latency-records" ]
              [ HH.thead_ [ HH.tr_ (map (\heading -> HH.th_ [ HH.text heading ]) [ "measured", "samples", "ms", "output", "input", "programs running then" ]) ]
              , HH.tbody_
                  ( device.records <#> \kept ->
                      HH.tr_
                        [ HH.td_ [ HH.text (String.replace (String.Pattern "T") (String.Replacement " ") (String.take 16 kept.measuredAt)) ]
                        , HH.td_ [ HH.text (whole kept.residualSamples) ]
                        , HH.td_ [ HH.text (show2 kept.residualMs) ]
                        , HH.td_ [ HH.text (channelName false device kept.out) ]
                        , HH.td_ [ HH.text (if kept.heardOn < 0 then "" else channelName true device kept.heardOn) ]
                        , HH.td [ cls "q-latency-why" ]
                            [ HH.text (String.joinWith ", " kept.clients <> (if kept.sameClients then "" else " (not the ones running now)")) ]
                        ]
                  )
              ]
        , HH.p [ cls "q-latency-check" ] [ HH.text ("Running now: " <> String.joinWith ", " seen.clientsNow <> ".") ]
        ]

  about =
    [ HH.div [ cls "q-calibrate-about" ]
        [ HH.p_ [ HH.text "The residual is the samples a sound takes to leave a device and come back, beyond what the buffers account for. The looper subtracts it when it places an overdub." ]
        , HH.p_ [ HH.text "A record belongs to one device. The looper takes the record for the device it has open, when it starts." ]
        , HH.p_ [ HH.text "The figure moves when another audio program opens the device, so each record lists the programs that were running. If they differ from the ones running now, measure again." ]
        , HH.p_ [ HH.text "On a device made of several (an aggregate), measure with the output and the input the looper uses: the figure is for that path." ]
        ]
    ]
