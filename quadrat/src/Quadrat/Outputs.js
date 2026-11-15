// The outputs routes of this server (`/api/volts…`). The JS owns the wire
// shape so the PureScript holds records with no `Maybe` in them: a missing
// run comes back as a flag and an empty record.

const text = (value) => String(value ?? "");
const number = (value) => Number(value ?? 0);

const noRun = {
  out: "", input: "", running: false, steps: [], finished: false,
  gain: 0, offsetVolts: 0, worstVolts: 0, restVolts: 0, problems: [], error: "", kept: "",
};

const nothing = (trouble) => ({ ok: false, trouble, sender: "", outputs: [], devices: [], records: [], hasRun: false, run: noRun });

export const seenImpl = () =>
  fetch("/api/volts")
    .then((answer) => answer.json())
    .then((d) => {
      if (!d.ok) return nothing(text(d.error) || "the server could not say");
      return {
        ok: true,
        trouble: text(d.trouble),
        sender: text(d.sender),
        outputs: (d.outputs ?? []).map((one) => ({ family: text(one.family), number: number(one.number), label: text(one.label), on: text(one.on) })),
        devices: (d.devices ?? []).map((device) => ({
          name: text(device.name), transport: text(device.transport), engine: !!device.engine,
          ins: (device.ins ?? []).map((one) => ({
            channel: number(one.channel), interface: text(one.interface), number: number(one.number), own: text(one.own),
          })),
        })),
        records: (d.records ?? []).map((kept) => ({
          hash: text(kept.hash), measuredAt: text(kept.measuredAt), out: text(kept.out), input: text(kept.in),
          gain: number(kept.gain), offsetVolts: number(kept.offsetVolts), worstVolts: number(kept.worstVolts),
        })),
        hasRun: !!d.run,
        run: !d.run ? noRun : {
          out: text(d.run.out), input: text(d.run.in), running: !!d.run.running,
          steps: (d.run.steps ?? []).map((step) => ({
            askedVolts: number(step.askedVolts), measuredVolts: number(step.measuredVolts),
            spreadVolts: number(step.spreadVolts), offVolts: number(step.offVolts), clipped: !!step.clipped,
          })),
          finished: !!d.run.result,
          gain: number(d.run.result?.gain), offsetVolts: number(d.run.result?.offsetVolts),
          worstVolts: number(d.run.result?.worstVolts), restVolts: number(d.run.result?.restVolts),
          problems: (d.run.problems ?? []).map(text), error: text(d.run.error), kept: text(d.run.kept),
        },
      };
    })
    .catch((error) => nothing(text(error.message ?? error)));

export const postImpl = (path) => (body) => () =>
  fetch(path, { method: "POST", headers: { "content-type": "application/json" }, body })
    .then((answer) => answer.json())
    .then((d) => ({ ok: !!d.ok, error: text(d.error) }))
    .catch((error) => ({ ok: false, error: text(error.message ?? error) }));
