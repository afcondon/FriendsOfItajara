// The latency routes of this server (`/api/latency…`). The JS owns the wire
// shape so the PureScript holds records with no `Maybe` in them: a missing
// engine or run comes back as a flag and an empty record.

const text = (value) => String(value ?? "");
const number = (value) => Number(value ?? 0);
const texts = (values) => (values ?? []).map(text);

const noRun = {
  device: "", out: "", input: "", running: false, steps: [], finished: false,
  residualSamples: 0, residualMs: 0, slopeBuffers: 0, problems: [], error: "", kept: "", said: "",
};

const socket = (one) => ({
  channel: number(one.channel), interface: text(one.interface), number: number(one.number), own: text(one.own),
});

const nothing = (trouble) => ({
  ok: false, trouble, clientsNow: [], devices: [], check: "",
  hasEngine: false, engine: { device: "", samples: 0, from: "" },
  hasRun: false, run: noRun,
});

export const seenImpl = () =>
  fetch("/api/latency")
    .then((answer) => answer.json())
    .then((d) => {
      if (!d.ok) return nothing(text(d.error) || "the server could not say");
      return {
        ok: true,
        trouble: text(d.trouble),
        clientsNow: texts(d.clientsNow),
        check: text(d.check),
        hasEngine: !!d.engine,
        engine: { device: text(d.engine?.device), samples: number(d.engine?.samples), from: text(d.engine?.from) },
        devices: (d.devices ?? []).map((device) => ({
          name: text(device.name),
          inputs: number(device.in),
          outputs: number(device.out),
          transport: text(device.transport),
          engine: !!device.engine,
          interfaces: (device.interfaces ?? []).map((one) => ({
            name: text(one.name), maker: text(one.maker), transport: text(one.transport),
            inputs: number(one.inputs), outputs: number(one.outputs), absent: !!one.absent,
            clock: !!one.clock, resampled: !!one.resampled, alone: !!one.alone, reported: number(one.reported),
          })),
          outs: (device.outs ?? []).map(socket),
          ins: (device.ins ?? []).map(socket),
          records: (device.records ?? []).map((kept) => ({
            hash: text(kept.hash), measuredAt: text(kept.measuredAt),
            residualSamples: number(kept.residualSamples), residualMs: number(kept.residualMs),
            slopeBuffers: number(kept.slopeBuffers), out: text(kept.out), input: text(kept.in),
            clients: texts(kept.clients), sameClients: !!kept.sameClients,
          })),
        })),
        hasRun: !!d.run,
        run: !d.run ? noRun : {
          device: text(d.run.device), out: text(d.run.out), input: text(d.run.in), running: !!d.run.running,
          steps: (d.run.steps ?? []).map((step) => ({
            buffer: number(step.buffer), heard: !!step.heard, on: text(step.on),
            samples: number(step.samples), spreadMs: number(step.spreadMs), why: text(step.why),
          })),
          finished: !!d.run.result,
          residualSamples: number(d.run.result?.residualSamples), residualMs: number(d.run.result?.residualMs),
          slopeBuffers: number(d.run.result?.slopeBuffers),
          problems: texts(d.run.problems), error: text(d.run.error), kept: text(d.run.kept), said: text(d.run.said),
        },
      };
    })
    .catch((error) => nothing(text(error.message ?? error)));

export const postImpl = (path) => (body) => () =>
  fetch(path, { method: "POST", headers: { "content-type": "application/json" }, body })
    .then((answer) => answer.json())
    .then((d) => ({ ok: !!d.ok, error: text(d.error) }))
    .catch((error) => ({ ok: false, error: text(error.message ?? error) }));
