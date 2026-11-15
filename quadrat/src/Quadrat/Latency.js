// The latency routes of this server (`/api/latency…`). The JS owns the wire
// shape so the PureScript holds records with no `Maybe` in them: a missing
// engine or run comes back as a flag and an empty record.

const text = (value) => String(value ?? "");
const number = (value) => Number(value ?? 0);
const texts = (values) => (values ?? []).map(text);

const noRun = {
  device: "", out: 0, running: false, steps: [], finished: false,
  residualSamples: 0, residualMs: 0, slopeBuffers: 0, problems: [], error: "", kept: "", said: "",
};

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
          engine: !!device.engine,
          members: (device.members ?? []).map((member) => ({
            name: text(member.name), inputs: number(member.in), firstInput: number(member.firstIn),
            outputs: number(member.out), firstOutput: number(member.firstOut), absent: !!member.absent,
          })),
          records: (device.records ?? []).map((kept) => ({
            hash: text(kept.hash), measuredAt: text(kept.measuredAt),
            residualSamples: number(kept.residualSamples), residualMs: number(kept.residualMs),
            slopeBuffers: number(kept.slopeBuffers), out: number(kept.out), heardOn: number(kept.heardOn ?? -1),
            clients: texts(kept.clients), sameClients: !!kept.sameClients,
          })),
        })),
        hasRun: !!d.run,
        run: !d.run ? noRun : {
          device: text(d.run.device), out: number(d.run.out), running: !!d.run.running,
          steps: (d.run.steps ?? []).map((step) => ({
            buffer: number(step.buffer), heard: !!step.heard, channel: number(step.channel ?? -1),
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
