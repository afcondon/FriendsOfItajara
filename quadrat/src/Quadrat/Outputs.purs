-- | **The Calibration page's Outputs tab: what voltage a control-voltage
-- | output gives for what it is asked.**
-- |
-- | The output is patched into a DC-coupled input, stepped across its range
-- | and read at each step. The line through the readings is its gain and
-- | offset, kept as a record of that output.
-- |
-- | **The reading is of the output and the input together.** Outputs
-- | measured on one input are right relative to each other; only a meter
-- | makes them right absolutely, and nothing here asks for one.
-- |
-- | Nothing reads the records yet: the daemon that drives the outputs does
-- | not correct them.
-- |
-- | The sweep, the judging and the keeping are the server's (`/api/volts`,
-- | over `itajara/daemon/scripts/volts.mjs`); this is the page for them.
-- |
-- | Polymorphic in the state, as `Quadrat.Latency` is: the page's owner
-- | carries one field, `calOutputs`.
module Quadrat.Outputs
  ( State
  , Seen
  , Output
  , Device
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
import Data.Number as Number
import Data.Number.Format (fixed, toStringWith)
import Data.String as String
import Effect (Effect)
import Effect.Aff (Milliseconds(..), delay)
import Effect.Aff.Class (class MonadAff, liftAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP

-- | An output that can be asked for a voltage: which family of them it
-- | belongs to (`es9`, `esx`), its number there, and what it is called.
type Output =
  { family :: String
  , number :: Int
  , label :: String
  -- | The module its socket is on.
  , on :: String
  }

-- | One input of a device. `channel` is its place in the device that is
-- | opened, counted from zero; the rest is how a person finds it.
type Socket =
  { channel :: Int
  , interface :: String
  , number :: Int
  , own :: String
  }

type Device =
  { name :: String
  , transport :: String
  -- | Whether the looper has this one open.
  , engine :: Boolean
  , ins :: Array Socket
  }

-- | A kept measurement of one output, with both ends in words.
type Kept =
  { hash :: String
  , measuredAt :: String
  , out :: String
  , input :: String
  , gain :: Number
  , offsetVolts :: Number
  -- | How far the worst step sat from the line.
  , worstVolts :: Number
  }

-- | One held voltage of a sweep.
type Step =
  { askedVolts :: Number
  , measuredVolts :: Number
  -- | How far the readings of this step were apart.
  , spreadVolts :: Number
  -- | How far it sits from the fitted line; zero until there is a line.
  , offVolts :: Number
  -- | At the input's limit, so left out of the line.
  , clipped :: Boolean
  }

type Run =
  { out :: String
  -- | The input read; empty until one has answered.
  , input :: String
  , running :: Boolean
  , steps :: Array Step
  -- | Whether it ran to a line; the four figures mean nothing until then.
  , finished :: Boolean
  , gain :: Number
  , offsetVolts :: Number
  , worstVolts :: Number
  -- | What the input read before the output was patched to move.
  , restVolts :: Number
  , problems :: Array String
  , error :: String
  , kept :: String
  }

type Seen =
  { ok :: Boolean
  , trouble :: String
  -- | Why no voltage can be sent; empty when one can.
  , sender :: String
  , outputs :: Array Output
  , devices :: Array Device
  -- | Newest first.
  , records :: Array Kept
  , hasRun :: Boolean
  , run :: Run
  }

type State =
  { seen :: Maybe Seen
  -- | The output, by its label. None is chosen for the person.
  , out :: String
  -- | The device whose inputs are read. The looper's, until another is
  -- | chosen.
  , through :: String
  -- | The input, as a channel of that device. None means whichever input
  -- | moves when the output does.
  , input :: Maybe Int
  , said :: String
  , watching :: Boolean
  }

initial :: State
initial = { seen: Nothing, out: "", through: "", input: Nothing, said: "", watching: false }

data Msg
  = Refresh
  | ChooseOut String
  | ChooseThrough String
  | ChooseIn String
  | Measure
  | Stop
  | Keep

foreign import seenImpl :: Effect (Promise Seen)
foreign import postImpl :: String -> String -> Effect (Promise { ok :: Boolean, error :: String })

handle
  :: forall r act slots output m
   . MonadAff m
  => Msg
  -> H.HalogenM { calOutputs :: State | r } act slots output m Unit
handle = case _ of
  Refresh -> do
    refresh
    st <- H.gets _.calOutputs
    when (maybe false (\seen -> seen.hasRun && seen.run.running) st.seen && not st.watching) watch

  ChooseOut label -> change _ { out = label, said = "" }

  -- The channels belong to the device, so another device is other inputs.
  ChooseThrough name -> change _ { through = name, input = Nothing, said = "" }

  ChooseIn chosen -> change _ { input = Int.fromString chosen, said = "" }

  Measure -> do
    st <- H.gets _.calOutputs
    case st.seen >>= \seen -> Array.find (\output -> output.label == st.out) seen.outputs of
      Nothing -> change _ { said = "choose the output the cable is in" }
      Just output -> do
        answer <- liftAff $ toAffE $ postImpl "/api/volts/measure"
          ( "{\"family\":" <> show output.family <> ",\"number\":" <> show output.number
              <> ",\"device\":" <> show st.through
              <> maybe "" (\input -> ",\"in\":" <> show input) st.input
              <> "}"
          )
        if answer.ok then do
          change _ { said = "" }
          refresh
          watch
        else change _ { said = answer.error }

  Stop -> do
    _ <- liftAff $ toAffE $ postImpl "/api/volts/stop" "{}"
    refresh

  Keep -> do
    answer <- liftAff $ toAffE $ postImpl "/api/volts/keep" "{}"
    change _ { said = if answer.ok then "" else answer.error }
    refresh
  where
  change f = H.modify_ \st -> st { calOutputs = f st.calOutputs }

  refresh = do
    seen <- liftAff (toAffE seenImpl)
    change \st -> st
      { seen = Just seen
      -- Until one is chosen, the device is the one the looper has open.
      , through = if st.through /= "" then st.through else maybe "" _.name (Array.find _.engine seen.devices)
      }

  -- Read the sweep as it goes, until it ends.
  watch = do
    change _ { watching = true }
    let
      again = do
        liftAff $ delay (Milliseconds 300.0)
        refresh
        seen <- H.gets _.calOutputs.seen
        when (maybe false (\latest -> latest.hasRun && latest.run.running) seen) again
    again
    change _ { watching = false }

-- ── The page ───────────────────────────────────────────────────────────────

cls :: forall r i. String -> HP.IProp (class :: String | r) i
cls = HP.class_ <<< HH.ClassName

-- | A voltage, to the millivolt.
volts :: Number -> String
volts = toStringWith (fixed 3)

-- | A small voltage, in millivolts.
millivolts :: Number -> String
millivolts value = toStringWith (fixed 1) (value * 1000.0)

gainOf :: Number -> String
gainOf = toStringWith (fixed 4)

when_ :: String -> String
when_ measuredAt = String.replace (String.Pattern "T") (String.Replacement " ") (String.take 16 measuredAt)

socketOwn :: Socket -> String
socketOwn socket =
  socket.interface <> " in " <> show socket.number
    <> (if String.trim socket.own == "" || String.trim socket.own == show socket.number then "" else " (" <> String.trim socket.own <> ")")

-- | The main column and the side column of the tab.
view :: forall w act. (Msg -> act) -> State -> { main :: Array (HH.HTML w act), side :: Array (HH.HTML w act) }
view wrap st = case st.seen of
  Nothing -> { main: [ HH.p [ cls "q-calibrate-said" ] [ HH.text "asking what outputs and inputs are here\x2026" ] ], side: about }
  Just seen | not seen.ok -> { main: [ HH.p [ cls "q-calibrate-said" ] [ HH.text seen.trouble ] ], side: about }
  Just seen -> { main: [ measuring seen, progress seen, standing seen ], side: about }
  where
  chosen seen = Array.find (\device -> device.name == st.through) seen.devices

  running seen = seen.hasRun && seen.run.running

  outputOptions seen =
    Array.groupBy (\one other -> one.on == other.on) seen.outputs <#> \group ->
      HH.optgroup [ HP.attr (HH.AttrName "label") (NonEmpty.head group).on ]
        ( NonEmpty.toArray group <#> \output ->
            HH.option [ HP.value output.label, HP.selected (output.label == st.out) ] [ HH.text output.label ]
        )

  inputOptions sockets =
    Array.groupBy (\one other -> one.interface == other.interface) sockets <#> \group ->
      HH.optgroup [ HP.attr (HH.AttrName "label") (NonEmpty.head group).interface ]
        ( NonEmpty.toArray group <#> \socket ->
            HH.option [ HP.value (show socket.channel), HP.selected (st.input == Just socket.channel) ] [ HH.text (socketOwn socket) ]
        )

  throughOptions seen =
    seen.devices <#> \device ->
      HH.option [ HP.value device.name, HP.selected (device.name == st.through) ]
        [ HH.text (String.trim device.name <> (if device.engine then " (what the looper opens)" else if device.transport == "aggregate" then " (aggregate)" else "")) ]

  measuring seen =
    HH.section [ cls "q-calibrate-controls" ]
      [ HH.p [ cls "q-latency-sentence" ]
          [ HH.text "Measure "
          , HH.select [ cls "q-slot", HP.disabled (running seen), HE.onValueChange (wrap <<< ChooseOut) ]
              ( [ HH.option [ HP.value "", HP.selected (st.out == "") ] [ HH.text "an output" ] ] <> outputOptions seen )
          , HH.text " on "
          , HH.select [ cls "q-slot", HP.disabled (running seen), HE.onValueChange (wrap <<< ChooseIn) ]
              ( [ HH.option [ HP.value "", HP.selected (st.input == Nothing) ] [ HH.text "whichever input moves" ] ]
                  <> maybe [] (\device -> inputOptions device.ins) (chosen seen)
              )
          , HH.text "."
          ]
      , HH.p [ cls "q-latency-through" ]
          [ HH.text "Inputs read through "
          , HH.select [ cls "q-slot is-small", HP.disabled (running seen), HE.onValueChange (wrap <<< ChooseThrough) ]
              ( [ HH.option [ HP.value "", HP.selected (st.through == "") ] [ HH.text "\x2014" ] ] <> throughOptions seen )
          , HH.text "."
          ]
      , HH.p [ cls "q-latency-check" ]
          [ HH.text "Patch a cable from the output to a DC-coupled input, and nothing else to the output: it goes from −10 V to 10 V over about ten seconds, then back to 0 V." ]
      , if seen.sender == "" then HH.text "" else HH.p [ cls "q-calibrate-said" ] [ HH.text seen.sender ]
      , HH.div [ cls "q-calibrate-acts" ]
          [ if running seen then HH.button [ cls "q-pill", HE.onClick \_ -> wrap Stop ] [ HH.text "Stop" ]
            else HH.button [ cls "q-pill", HP.disabled (st.through == "" || st.out == "" || seen.sender /= ""), HE.onClick \_ -> wrap Measure ] [ HH.text "Measure" ]
          ]
      , if st.said == "" then HH.text "" else HH.p [ cls "q-calibrate-said" ] [ HH.text st.said ]
      ]

  progress seen =
    if not seen.hasRun then HH.text ""
    else
      let
        run = seen.run
      in
        HH.section [ cls "q-latency-run" ]
          [ HH.h3 [ cls "q-latency-heading" ]
              [ HH.text (run.out <> (if run.input == "" then "" else " on " <> run.input) <> (if run.running then ": measuring\x2026" else "")) ]
          , if run.error /= "" then HH.p [ cls "q-calibrate-said" ] [ HH.text ("No result: " <> run.error) ]
            else if not run.finished then HH.text ""
            else
              HH.div [ cls "q-latency-result" ]
                ( [ HH.p [ cls "q-latency-figure" ]
                      [ HH.text (gainOf run.gain), HH.span [ cls "q-calibrate-cents" ] [ HH.text (" V per volt asked, " <> signed (millivolts run.offsetVolts) <> " mV") ] ]
                  , HH.p_
                      [ HH.text
                          ( "Asked for 5 V, it gives " <> volts (run.gain * 5.0 + run.offsetVolts) <> " V; to get 5 V, ask for "
                              <> volts ((5.0 - run.offsetVolts) / run.gain) <> " V. The worst step is " <> millivolts run.worstVolts
                              <> " mV off the line. The input read " <> millivolts run.restVolts <> " mV with the output at 0 V."
                          )
                      ]
                  ]
                    <>
                      if run.kept /= "" then [ HH.p [ cls "q-calibrate-said" ] [ HH.text "Kept." ] ]
                      else case Array.head run.problems of
                        Just problem -> [ HH.p [ cls "q-calibrate-said" ] [ HH.text ("Not fit to keep: " <> problem <> ".") ] ]
                        Nothing ->
                          [ HH.div [ cls "q-calibrate-acts" ]
                              [ HH.button [ cls "q-pill", HP.title "store the record of this output", HE.onClick \_ -> wrap Keep ] [ HH.text "Keep" ] ]
                          ]
                )
          , if Array.null run.steps then HH.text ""
            else
              HH.table [ cls "q-calibrate-steps" ]
                [ HH.thead_ [ HH.tr_ (map (\heading -> HH.th_ [ HH.text heading ]) [ "asked, V", "measured, V", "off the line, mV", "spread, mV" ]) ]
                , HH.tbody_
                    ( run.steps <#> \step ->
                        HH.tr [ cls (if step.clipped || Number.abs step.offVolts > 0.05 then "is-suspect" else "") ]
                          [ HH.td_ [ HH.text (toStringWith (fixed 2) step.askedVolts) ]
                          , HH.td_ [ HH.text (volts step.measuredVolts) ]
                          , HH.td_ [ HH.text (if step.clipped then "at the input\x2019s limit" else if run.finished then signed (millivolts step.offVolts) else "") ]
                          , HH.td_ [ HH.text (millivolts step.spreadVolts) ]
                          ]
                    )
                ]
          ]

  signed figure =
    if figure == "0.0" || figure == "-0.0" then "0.0"
    else if String.take 1 figure == "-" then "\x2212" <> String.drop 1 figure
    else "+" <> figure

  -- | Every output, with the newest record of it.
  standing seen =
    HH.section [ cls "q-latency-run" ]
      [ HH.h3 [ cls "q-latency-heading" ] [ HH.text "On record" ]
      , HH.table [ cls "q-calibrate-steps q-outputs-records" ]
          [ HH.thead_ [ HH.tr_ (map (\heading -> HH.th_ [ HH.text heading ]) [ "output", "gain", "offset, mV", "worst, mV", "read on", "measured" ]) ]
          , HH.tbody_
              ( seen.outputs <#> \output ->
                  case Array.find (\kept -> kept.out == output.label) seen.records of
                    Nothing -> HH.tr_ [ HH.td_ [ HH.text output.label ], HH.td [ HP.colSpan 5, cls "q-latency-why" ] [ HH.text "never measured" ] ]
                    Just kept ->
                      HH.tr_
                        [ HH.td_ [ HH.text output.label ]
                        , HH.td_ [ HH.text (gainOf kept.gain) ]
                        , HH.td_ [ HH.text (signed (millivolts kept.offsetVolts)) ]
                        , HH.td_ [ HH.text (millivolts kept.worstVolts) ]
                        , HH.td_ [ HH.text kept.input ]
                        , HH.td_ [ HH.text (when_ kept.measuredAt) ]
                        ]
              )
          ]
      , HH.p [ cls "q-latency-check" ] [ HH.text "Nothing reads these yet: the outputs are not corrected by them." ]
      ]

  about =
    [ HH.div [ cls "q-calibrate-about" ]
        [ HH.p_ [ HH.text "An output asked for 5 V gives something near 5 V. This measures how near: the output is stepped across its range into an input, and the line through the readings is its gain and offset." ]
        , HH.p_ [ HH.text "The input must be DC-coupled, or it lets go of a held voltage. The sweep checks, and says so." ]
        , HH.p_ [ HH.text "The reading is of the output and the input together, so measure every output on the same input: they are then right relative to each other. Only a meter makes them right absolutely." ]
        , HH.p_ [ HH.text "Gates are on or off, and have nothing to measure." ]
        ]
    ]
