// Monitor de procesos en vivo (2026-11-10) dentro de la barra «En construcción».
// Solo para el usuario mientras construye, no para la web pública: procesos/90_mantener/monitor.py sirve
// el estado en su puerto (MONITOR_URL) de las direcciones locales y aquí solo se pide si la
// página se abre desde una dirección privada. Publicada, no hace ninguna petición.
// progreso.html llama a monitorVivo.vivo() y monitorVivo.montar().
// Lista de procesos por GPU (2026-11-16): estilo propio, solo del monitor (no toca base.scss).
(() => { const st = document.createElement("style"); st.textContent = `
.mon-modal .mon-gpus2 { grid-template-columns: 1fr 1fr 1fr !important; }
.mon-cpu .mon-gpu-procs li .mon-mem { min-width: 4.2rem; text-align: right; }
@media (max-width: 760px) { .mon-modal .mon-gpus2 { grid-template-columns: 1fr !important; } }
.mon-modal .mon-gpu ul.mon-gpu-procs { height: auto !important; max-height: 9.5rem; overflow: auto; margin: .25rem 0 0; padding: 0; list-style: none; }
.mon-gpu-procs li { display: flex !important; gap: .4rem; align-items: baseline; height: auto !important; font-size: .82em; padding: .05rem 0; }
.mon-gpu-procs li .mon-pieza { flex: 1; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; color: #777; }
.mon-gpu-procs li .mon-mem { color: #777; white-space: nowrap; }
.mon-gpu-procs li.ocioso, .mon-gpu-procs li.ajeno { opacity: .7; }
.mon-gpu-procs li em { font-style: normal; color: #888; border: 1px solid #bbb; border-radius: 3px; padding: 0 .3rem; font-size: .85em; }
.mon-carga { font-size: .82em; margin: .1rem 0; } .mon-carga.ajeno b { color: #b45309; }
`; document.head.appendChild(st); })();
const BASE_MON = new URL(document.currentScript.src).origin;
window.monitorVivo = (() => {
  const LOCAL = true;  // el script solo se carga si datos/monitor_conf.json existe (loader en progreso.html)
  const URL = `${BASE_MON}/monitor.json`;
  const leer = async () => {
    if (!LOCAL) return null;
    try {
      const r = await fetch(URL + "?t=" + Date.now(), {cache: "no-store"});
      if (!r.ok) return null;
      const d = await r.json();
      return Date.now() / 1000 - d.generado < 60 ? d : null;
    } catch (e) { return null; }
  };
  const esc = s => String(s ?? "").replace(/[&<>"]/g, c => ({"&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;"}[c]));
  const num = (v, dec = 0) => Number(v).toLocaleString("es-ES", {maximumFractionDigits: dec, minimumFractionDigits: dec, useGrouping: "always"});
  const dur = s => { s = Math.max(0, Math.round(s)); const d = Math.floor(s / 86400), h = Math.floor(s % 86400 / 3600), m = Math.floor(s % 3600 / 60);
    return d ? `${d} d ${h} h` : h ? `${h} h ${m} min` : m ? `${m} min` : `${s} s`; };
  const hace = t => "hace " + dur(Date.now() / 1000 - t);
  const barra = (f, txt, cls = "") => `<span class="mon-barra ${cls}" title="${esc(txt)}"><i style="width:${Math.round(100 * Math.max(0, Math.min(1, f)))}%"></i></span>`;
  // A qué pestaña sirve cada tarea: en esa pestaña se remarca con un marco fino
  const PAG = location.pathname.split("/").pop().replace(".html", "") || "index";
  const SECCION = {dicen: "hechos", hacen: "verdad", programas: "verdad", habla: "hechos", haz: "verdad", ahora: "hoy", opinan: "opinion", opina: "opinion", hechos: "hechos", index: "verdad", hoy: "hoy", opinion: "opinion", "bot-lab": "botlab", "about-bots": "botlab", "nota-05-bots": "botlab",
                   metapolitica: "metapolitica", ratios: "metapolitica", parentescos: "metapolitica", tertulias: "metapolitica", activos: "metapolitica", presencia: "metapolitica"}[PAG];
  const SIRVE = {"Servidor ASR": "hechos hoy", "Whisper (transcribir)": "hechos hoy", "Separar voces (pyannote)": "hechos hoy", "Cola de medios": "hechos hoy", "Cola de medios (bucle)": "hechos hoy",
                 "Retranscripción": "hechos", "Mítines YouTube": "hechos", "Contexto qwen3:8b (pasada)": "hechos", "Ollama (modelo local)": "hechos", contexto: "hechos", "Nube": "hechos hoy", "Nube (continuo)": "hechos hoy", "Nube (recogida)": "hechos hoy",
                 "BORME": "verdad", "Notas de prensa": "metapolitica verdad", "Diario": "hoy metapolitica opinion",
                 atrasado: "hechos hoy", rehacer: "hechos", borme: "verdad", youtube: "hechos", colas: "hechos hoy", nube: "hechos hoy"};
  const sec = k => SECCION && (SIRVE[k] ?? "").split(" ").includes(SECCION) ? " mon-sec" : "";
  const NOM_TIPO = {entrevista: "entrevistas", programa: "programas", tertulia: "tertulias", mitin: "mítines"};
  const tipos = o => Object.entries(o ?? {}).sort((a, b) => b[1] - a[1]).map(([k, v]) => `${num(v)} ${NOM_TIPO[k] ?? k}`).join(" · ") || "nada";

  const equipo = e => `<div class="mon-equipo">
      <div><span>CPU</span>${barra(e.cpu / 100, e.cpu + " %")}<b title="${e.nucleos} núcleos · carga ${num(e.carga, 1)}">${num(e.cpu)} %</b></div>
      <div><span>RAM</span>${barra(e.ram / e.ram_total, "")}<b>${num(e.ram, 1)} de ${e.ram_total} GB</b></div>
      <div><span>Disco</span>${barra(1 - e.disco_libre / e.disco_total, "", e.disco_libre < 80 ? "alerta" : "")}<b title="${e.disco_libre < 50 ? "la cola se para por debajo de 50 GB" : ""}">${num(e.disco_libre)} GB libres de ${num(e.disco_total)}</b></div>
    </div>`;

  const gpu = g => `<div class="mon-gpu">
      <div class="mon-gpu-cab"><b>GPU ${g.i} · ${esc(g.nombre)}</b><span>${num(g.temp)} °C${g.w != null ? ` · ${num(g.w)} W${g.w_max ? " de " + num(g.w_max) : ""}` : ""}</span></div>
      <div class="mon-fila"><span>Uso</span>${barra(g.uso / 100, "")}<b>${num(g.uso)} %</b></div>
      <div class="mon-fila"><span>Mem.</span>${barra(g.mem / g.mem_total, "")}<b>${num(g.mem / 1024, 1)} / ${num(g.mem_total / 1024)} GB</b></div>
      ${g.carga_de ? `<div class="mon-carga${g.carga_de.ajeno ? " ajeno" : ""}">Carga de: <b>${esc(g.carga_de.tarea)}</b>${g.carga_de.ajeno ? " · no es del proyecto" : ""}</div>` : ""}
      <ul class="mon-gpu-procs">${[...g.procesos].sort((x, y) => (x.ocioso ? 1 : 0) - (y.ocioso ? 1 : 0) || y.mem - x.mem).map(q =>
        `<li class="${q.ocioso ? "ocioso" : ""}${q.ajeno ? " ajeno" : ""}"><span class="mon-punto${q.ocioso || q.ajeno ? "" : " vivo"}"></span><b>${esc(q.tarea)}</b>${q.ocioso ? "<em>ocioso</em>" : ""}<span class="mon-pieza">${esc(q.pieza || "")}${q.para && !String(q.pieza || "").includes(q.para) ? " · " + esc(q.para) : ""}</span><span class="mon-mem">${num(q.mem / 1024, 1)} GB</span></li>`).join("") || `<li class="mon-vacio">Sin procesos con memoria</li>`}</ul>
    </div>`;


  // cuadro CPU (2026-11-23): procesos que más consumen; los forks de R van sumados bajo su padre
  const cpuCuadro = (e, t) => `<div class="mon-gpu mon-cpu">
      <div class="mon-gpu-cab"><b>CPU · ${num(e.nucleos)} hilos</b><span>carga ${num(e.carga, 1)}</span></div>
      <div class="mon-fila"><span>Uso</span>${barra(e.cpu / 100, "")}<b>${num(e.cpu)} %</b></div>
      <div class="mon-fila"><span>RAM</span>${barra(e.ram / e.ram_total, "")}<b>${num(e.ram, 1)} / ${num(e.ram_total)} GB</b></div>
      <ul class="mon-gpu-procs">${(t || []).map(q => `<li class="${q.ajeno ? "ajeno" : ""}" title="${q.n > 1 ? q.n + " procesos (forks) sumados · " : ""}en marcha ${dur(Date.now() / 1000 - q.desde)} · % de un hilo (100 = un hilo completo)"><span class="mon-punto${q.ajeno ? "" : " vivo"}"></span><b>${esc(q.nombre)}</b>${q.n > 1 ? `<em>×${q.n}</em>` : ""}<span class="mon-pieza">${num(q.cpu)} % · ${dur(Date.now() / 1000 - q.desde)}</span><span class="mon-mem">${num(q.ram / 1024, 1)} GB</span></li>`).join("") || `<li class="mon-vacio">Sin procesos activos</li>`}</ul>
    </div>`;

  const colas = c => {
    if (!c || c.error) return `<p class="mon-vacio">${c?.error ? "Base ocupada: " + esc(c.error) : "Sin datos"}</p>`;
    const r = c.rehacer;
    return `<dl class="mon-colas">
      <dt>Por capturar</dt><dd>${tipos(c.por_capturar)}${c.por_capturar_yt ? ` <em>· ${num(c.por_capturar_yt)} de YouTube en espera</em>` : ""}</dd>
      <dt>Por transcribir</dt><dd>${tipos(c.por_transcribir)}</dd>
      <dt>En la nube</dt><dd>${num(c.en_nube[0])} audios · ${num(c.en_nube[1])} h</dd>
      <dt>Hecho en 24 h</dt><dd>${num(c.hechas_24h[0])} transcripciones · ${num(c.hechas_24h[1])} h de audio${c.ultima ? ` <em>· la última ${hace(Date.parse(c.ultima) / 1000)}</em>` : ""}</dd>
      ${r ? `<dt>Retranscripción</dt><dd class="mon-dd-barra">${barra(r.hechas / r.total, "")}<span>${num(r.hechas)} de ${num(r.total)} · grupo ${r.grupo} de 3</span></dd>` : ""}
    </dl>`;
  };

  const ESTADO = {RUNNING: "encendida", STAGING: "arrancando", PROVISIONING: "arrancando", TERMINATED: "apagada", STOPPING: "apagándose", SUSPENDED: "suspendida",
                  running: "encendida", pending: "arrancando", stopped: "apagada", stopping: "apagándose", terminated: "borrada",
                  "VM running": "encendida", "VM starting": "arrancando", "VM deallocated": "apagada", "VM stopped": "parada"};
  const nube = (n, v) => {
    if (!n || !n.actualizado) return `<p class="mon-vacio">Consultando…</p>`;
    const prov = (nombre, x, extra = "", tip = "") => {
      if (!x) return "";
      const ms = x.maquinas ?? [];
      return `<li title="${esc(tip)}"><b>${nombre}</b>${ms.length ? ms.map(m => { const e = ESTADO[m.estado] ?? m.estado, on = /encendida|arrancando/.test(e);
          return `<span class="mon-maq"><span class="mon-punto ${on ? "vivo" : "apagado"}"></span>${esc(m.nombre)} <em>${esc(m.tipo)} · ${esc(m.zona)} · ${esc(e)}</em></span>`; }).join("")
        : `<span class="mon-maq"><span class="mon-punto apagado"></span><em>sin máquinas</em></span>`}${extra}</li>`;
    };
    const g = n.google;
    const vacia = ![g, n.azure, n.aws].some(x => x && (x.maquinas ?? []).length) && !(g && (g.pendiente || g.hecho));
    const vastFila = (() => {
      if (!v) return "";
      const ms = v.maquinas ?? [];
      const rojo = v.alerta?.length ? " mon-rojo" : "";
      const cred = v.credito != null ? `<span class="mon-maq"><em>crédito <b>${num(v.credito, 2)} $</b></em></span>` : "";
      return `<li class="${rojo}" title="${v.alerta?.length ? "SIGUE ENCENDIDA en data/vast/instancias.csv: " + esc(v.alerta.join(", ")) : "Instancias y crédito de vast.ai, solo lectura"}"><b>vast.ai</b>${v.ok ? (ms.length ? ms.map(m => `<span class="mon-maq"><span class="mon-punto ${/running/i.test(m.estado) ? "vivo" : "apagado"}"></span>${esc(m.gpu)} <em>${num(m.dph, 3)} $/h · ${num(m.min)} min · ${num(m.gasto, 2)} $${m.lugar ? " · " + esc(m.lugar) : ""}</em></span>`).join("")
        : `<span class="mon-maq"><span class="mon-punto apagado"></span><em>sin máquinas</em></span>`) : `<span class="mon-maq"><em>sin respuesta</em></span>`}${cred}${v.alerta?.length ? `<span class="mon-maq mon-rojo"><b>SIGUE ENCENDIDA</b></span>` : ""}</li>`; })();
    return `<ul class="mon-nube" title="Consultado ${hace(n.actualizado)} (cada 2 min; vast.ai cada 4)">
      ${vacia ? `<li><b title="Google, Azure y AWS">Nube</b><span class="mon-maq"><span class="mon-punto apagado"></span><em>sin máquinas</em></span></li>` : prov("Google", g, "", g && g.pendiente != null ? `Bucket: ${num(g.pendiente)} por transcribir · ${num(g.hecho)} hechos sin recoger` : "")}
      ${vacia ? "" : prov("Azure", n.azure) + prov("AWS", n.aws)}${vastFila}
    </ul>`;
  };

  const minipc = m => {
    if (!m || !m.actualizado) return `<p class="mon-vacio">Consultando…</p>`;
    if (!m.ok) return `<ul class="mon-nube mon-mp"><li><span class="mon-punto apagado"></span><em>sin conexión</em></li></ul>`;
    const k = m.maquina, T = m.trabajos ?? [];
    const act = T.filter(t => t.estado === "CORRIENDO"), cola = T.filter(t => !t.hecho && t.estado !== "CORRIENDO" && t.estado !== "ERROR"), hoy = T.filter(t => t.hoy).length, hechas = T.filter(t => t.hecho).length;
    const prog = t => { const tot = Number(t.total || 0), h = Number(t.hechos || t.ficheros || 0); return tot > 0 ? barra(h / tot, `${h} de ${tot}`) + `<em>${num(h)} de ${num(tot)}</em>` : `<em>${esc(t.ficheros)} ficheros · ${esc(t.tam)}</em>`; };
    const ef = (m.efecto ?? []).filter(e => e.texto !== "sin efecto en el plan" || act.length).map(e => `<span title="${esc(e.tip)}"> · ${esc(e.texto)}</span>`).join("");
    return `<ul class="mon-nube mon-mp">
      <li title="${esc(k.trabajos_activos)} trabajo(s) activo(s) · consultado ${hace(m.actualizado)} (cada 60 s)"><span class="mon-punto ${k.parar === "SI" ? "apagado" : "vivo"}"></span><em>CPU ${esc(k.cpu)} · RAM ${esc(k.ram)} · ${esc(k.disco_libre)} libres · ${esc(k.red_mbs)} MB/s${k.parar === "SI" ? " · PARAR puesto" : ""}</em></li>
      ${act.map(t => `<li class="mon-act" title="${esc(t.tarea)} · ${esc(t.http_err)} err. HTTP · log ${esc((t.ult_log ?? "").replace("hace_", "hace "))}"><span class="mon-punto vivo"></span><b>${esc(t.id)}</b>${t.colgado ? " <em>¿colgado?</em>" : ""}${prog(t)}</li>`).join("") || `<li class="mon-vacio">Sin tarea activa</li>`}
      ${T.some(t => t.estado === "ERROR" && !t.revisado) ? `<li title="${esc(T.filter(t => t.estado === "ERROR" && !t.revisado).map(t => t.id + ": " + (t.nota ?? "sin nota")).join("\n"))}"><em>Terminó con error: ${T.filter(t => t.estado === "ERROR" && !t.revisado).map(t => esc(t.id)).join(", ")} (causa al pasar el ratón)</em></li>` : ""}
      ${cola.length ? `<li title="${esc(cola.map(t => t.id).join(", "))}"><em>En cola: ${cola.slice(0, 3).map(t => esc(t.id)).join(", ")}${cola.length > 3 ? ` +${cola.length - 3}` : ""}</em></li>` : ""}
      <li><em title="${hechas} hechas en total">${hoy} ${hoy === 1 ? "hecha" : "hechas"} hoy${ef}</em></li>
    </ul>`;
  };

  const registros = rs => `<ul class="mon-reg">${Object.entries(rs ?? {}).filter(([, v]) => v).map(([k, v]) =>
      `<li class="${sec(k)}"><b>${esc(k)}</b><span title="${esc(v.linea)}">${esc(v.linea)}${v.avance != null ? ` <em>(audio en curso: ${v.avance} %)</em>` : ""}</span><em>${hace(v.mod)}</em></li>`).join("")}</ul>`;

  // Línea de tiempo: de ahora al fin previsto de cada trabajo (procesos/90_mantener/monitor.py, plan()).
  const DIA = d => new Date(d * 1000).toLocaleDateString("es-ES", {weekday: "short", day: "numeric"});
  const HORA = d => new Date(d * 1000).toLocaleString("es-ES", {weekday: "short", day: "numeric", month: "short", hour: "2-digit", minute: "2-digit"});
  const plan = pl => {
    if (!pl || !pl.trabajos?.length) return `<p class="mon-vacio">Calculando…</p>`;
    const t0 = Date.now() / 1000;
    const fines = pl.trabajos.map(x => x.fin).filter(Boolean);
    const t1 = Math.min(t0 + 21 * 86400, Math.max(t0 + 2 * 86400, ...fines, ...(pl.hitos ?? []).map(h => h.t).filter(t => t < t0 + 21 * 86400)) + 6 * 3600);
    const x = t => `${(100 * (Math.min(t1, Math.max(t0, t)) - t0) / (t1 - t0)).toFixed(2)}%`;
    // marcas de día a medianoche
    const marcas = []; const d = new Date(t0 * 1000); d.setHours(24, 0, 0, 0);
    const paso = (t1 - t0) > 10 * 86400 ? 2 : 1;
    for (let k = 0; d.getTime() / 1000 < t1; k++, d.setDate(d.getDate() + 1)) if (k % paso === 0) marcas.push(d.getTime() / 1000);
    const hitos = (pl.hitos ?? []).filter(h => h.t > t0 && h.t < t1);
    const fila = j => {
      const blq = j.tipo === "bloqueo", ok = j.hecho || (j.quedan === 0 && j.tipo !== "bloqueo");  // terminado: sin barra negra
      if (ok) return `<div class="mon-trab${sec(j.id)}" style="opacity:.55"><div><b>${esc(j.nombre)}</b> <em>terminado</em></div>
        <div class="mon-pista" title="${esc(j.detalle ?? "")}"><span class="mon-fin" style="left:0">✓ hecho${j.detalle ? " · " + esc(j.detalle.split(" · ")[0]) : ""}</span></div></div>`;
      const fin = j.fin ? `<span class="mon-fin" style="left:min(${x(j.fin)}, calc(100% - 9rem))">${blq ? "hasta " : "≈ "}<b>${HORA(j.fin)}</b> · en ${dur(j.fin - t0)}</span>`
        : `<span class="mon-fin" style="left:0">${j.ritmo === 0 ? "sin ritmo medido aún" : "sin fecha (parado)"}</span>`;
      return `<div class="mon-trab${sec(j.id)}"><div><b>${esc(j.nombre)}</b> <em>${j.quedan != null ? `quedan ${num(j.quedan)} ${esc(j.unidad)}${j.ritmo ? ` · ${num(j.ritmo, 1)}/h` : ""}` : esc(j.detalle ?? "")}</em>${j.con_minipc ? ` <em title="Con el mini PC: ritmo ${num(j.con_minipc.ritmo, 1)}/h, fin ${HORA(j.con_minipc.fin)} (solo el principal: ${j.fin ? HORA(j.fin) : "—"})">· con mini PC ${j.con_minipc.gana_h >= 0.1 ? "−" + num(j.con_minipc.gana_h, 1) + " h" : "sin efecto"}</em>` : ""}</div>
        <div class="mon-pista" title="${esc(j.detalle ?? "")}${j.recursos?.length ? "\nCon: " + esc(j.recursos.join(", ")) : ""}">
          <span class="mon-tramo ${blq ? "bloqueo" : j.fin ? "" : "sin-fin"}" style="left:0;width:${j.fin ? x(j.fin) : "25%"}"></span>${fin}</div></div>`;
    };
    const maq = pl.maquinas ?? [];
    return `<div class="mon-plan">
      <div class="mon-eje">${marcas.map(t => `<span style="left:${x(t)}">${DIA(t)}</span>`).join("")}</div>
      <div style="position:relative">
        <div style="position:absolute;left:13rem;right:0;top:0;bottom:0">
          <span class="mon-ahora" style="left:0" title="ahora"></span>
          ${hitos.map((h, i) => `<span class="mon-hito" style="left:${x(h.t)}" title="${esc(h.texto)}"><span>${i + 1}</span></span>`).join("")}</div>
        ${pl.trabajos.map(fila).join("")}
      </div>
      ${hitos.length ? `<p class="mon-recursos">${hitos.map((h, i) => `<b>${i + 1}</b> ${esc(h.texto)} (${HORA(h.t)})`).join(" · ")}</p>` : ""}

    </div>`;
  };

  // Tendencias (historial en memoria de procesos/90_mantener/monitor.py, /historial.json): SVG en línea, sin bibliotecas
  const HORA2 = t => new Date(t * 1000).toLocaleTimeString("es-ES", {hour: "2-digit", minute: "2-digit"});
  const tendencia = (titulo, actual, H, series, opc = {}) => {
    const W = 300, Hh = 64, pts = H.filter(h => h.t);
    if (pts.length < 2) return `<div class="mon-tend"><h6>${titulo}</h6><p class="mon-vacio">Reuniendo datos…</p></div>`;
    const t0 = Math.min(...pts.map(p => p.t)), t1 = Math.max(...pts.map(p => p.t));
    let vals = opc.apilado ? pts.map(p => (p.rl ?? 0) + (p.rn ?? 0)) : series.flatMap(s => pts.map(p => s.v(p)).filter(v => v != null));
    if (!vals.length) return `<div class="mon-tend"><h6>${titulo}</h6><p class="mon-vacio">Sin datos aún</p></div>`;
    const lo = opc.min ?? Math.min(...vals), hi = opc.max ?? Math.max(...vals, lo + 1e-9);
    const X = t => ((t - t0) / (t1 - t0) * W).toFixed(1), Y = v => (Hh - 3 - (v - lo) / (hi - lo || 1) * (Hh - 6)).toFixed(1);
    const linea = s => { const q = pts.filter(p => s.v(p) != null); return q.length ? `<polyline class="${s.cls}" points="${q.map(p => X(p.t) + "," + Y(s.v(p))).join(" ")}"></polyline>` : ""; };
    let extra = "";
    if (opc.apilado) {  // ritmo local + nube, área apilada
      const q = pts.filter(p => p.rl != null || p.rn != null), tot = p => (p.rl ?? 0) + (p.rn ?? 0);
      const area = (sup, inf, cls) => `<polygon class="${cls}" points="${q.map(p => X(p.t) + "," + Y(sup(p))).join(" ")} ${[...q].reverse().map(p => X(p.t) + "," + Y(inf(p))).join(" ")}"></polygon>`;
      extra = area(p => p.rl ?? 0, () => 0, "a-local") + area(tot, p => p.rl ?? 0, "a-nube") + `<polyline class="l-tot" points="${q.map(p => X(p.t) + "," + Y(tot(p))).join(" ")}"></polyline>`;
      let prev = null;
      for (const p of pts) { if (p.maq != null) { if (prev != null && p.maq !== prev) extra += `<line class="marca" x1="${X(p.t)}" x2="${X(p.t)}" y1="0" y2="${Hh}"><title>${HORA2(p.t)}: ${p.maq} máquina${p.maq === 1 ? "" : "s"} en la nube</title></line>`; prev = p.maq; } }
    }
    const paso = Math.max(1, Math.floor(pts.length / 240));
    const zonas = pts.filter((_, i) => i % paso === 0).map((p, i, arr) => { const x0 = X(p.t), x1 = i + 1 < arr.length ? X(arr[i + 1].t) : W;
      return `<rect x="${x0}" y="0" width="${Math.max(1, x1 - x0)}" height="${Hh}" fill="transparent"><title>${HORA2(p.t)} · ${opc.tip(p)}</title></rect>`; }).join("");
    const eje = [0, .25, .5, .75, 1].map(f => `<span>${HORA2(t0 + f * (t1 - t0))}</span>`).join("");
    return `<div class="mon-tend"><h6>${titulo} <b>${actual}</b></h6>
      <svg viewBox="0 0 ${W} ${Hh}" preserveAspectRatio="none" role="img" aria-label="${titulo}">
        <line class="base" x1="0" x2="${W}" y1="${Hh - 3}" y2="${Hh - 3}"></line>${extra}${series.map(linea).join("")}${zonas}</svg>
      <div class="mon-teje">${eje}</div><p class="mon-nota">${opc.nota ?? ""}${opc.rango ? ` ${opc.rango(lo, hi)}` : ""}</p></div>`;
  };
  const tendencias = (H, d) => {
    H = H ?? [];
    const u = H.filter(h => h.g0 != null).at(-1) ?? {}, r = H.filter(h => h.rl != null && !h.base).at(-1) ?? {};
    const fa = H.filter(h => h.fa).at(-1);
    const FIN = t => new Date(t * 1000).toLocaleString("es-ES", {weekday: "short", day: "numeric", hour: "2-digit", minute: "2-digit"});
    return `<div class="mon-tends">
      ${tendencia("Uso de GPU", d.gpus.map(g => `GPU${g.i} ${num(g.uso)} %`).join(" · "), H.filter(h => h.g0 != null),
        [{cls: "l-g0", v: p => p.g0}, {cls: "l-g1", v: p => p.g1}], {min: 0, max: 100, tip: p => `GPU0 ${p.g0} % · GPU1 ${p.g1} %`, nota: "Línea continua GPU 0, discontinua GPU 1. Escala 0–100 %."})}
      ${H.some(h => h.mp) ? tendencia("CPU del mini PC", `${num(H.filter(h => h.mp).at(-1).mp)} %`, H.filter(h => h.mp),
        [{cls: "l-g0", v: p => +p.mp}], {min: 0, max: 100, tip: p => `mini PC ${p.mp} % de CPU`, nota: "Escala 0–100 %. Si está casi siempre bajo, compensa delegarle más."}) : ""}
      ${tendencia("Ritmo de transcripción", `${num((r.rl ?? 0) + (r.rn ?? 0), 0)} h/h`, H,
        [], {min: 0, apilado: true, tip: p => `local ${num(p.rl ?? 0, 1)} + nube ${num(p.rn ?? 0, 1)} h de audio/h`, nota: "Horas de audio por hora: gris oscuro local, claro nube. Líneas verticales: cambia el nº de máquinas.", rango: (a, b) => `Máx. ${num(b, 0)} h/h.`})}
    </div>`;
  };
  // Fin previsto de lo atrasado a lo largo de los días: reconstruido con la base (trazo claro) + medido en vivo (trazo oscuro)
  const largo = (L, ahora) => {
    if (!L || !L.inicio) return "";
    const ini = Date.parse(L.inicio + "T00:00:00") / 1000, t1 = ahora;
    const t0 = VER_TODO ? ini : Math.max(ini, t1 - 5 * 86400);
    const rec = (L.reconstruido ?? []).filter(p => p.fa && p.t >= t0), viv = (L.vivo ?? []).filter(p => p.fa && p.t >= t0);
    // media móvil (7 puntos) para quitar el zigzag; el tooltip sigue dando el valor sin suavizar
    const suave = q => q.map((p, i) => { const v = q.slice(Math.max(0, i - 3), i + 4); return {...p, fs: v.reduce((a, x) => a + x.fa, 0) / v.length}; });
    if (rec.length + viv.length < 2) return `<div class="mon-largo"><h6>Fin previsto de lo atrasado, día a día</h6><p class="mon-vacio">Reuniendo datos…</p></div>`;
    const topes = [...rec, ...viv].map(p => p.fa).sort((a, b) => a - b), cap = t1 + 30 * 86400;
    const ymax = Math.min(t1 + (VER_TODO ? 30 : 15) * 86400, Math.max(t1 + 3 * 86400, topes[Math.floor(topes.length * .95)] ?? t1)), ymin = t0;
    const W = 1000, H = 130, X = t => (t - t0) / (t1 - t0) * W, Y = t => H - (Math.min(ymax, Math.max(ymin, t)) - ymin) / (ymax - ymin) * H;
    const F = t => new Date(t * 1000).toLocaleString("es-ES", {weekday: "short", day: "numeric", month: "short", hour: "2-digit", minute: "2-digit"});
    const D = t => new Date(t * 1000).toLocaleDateString("es-ES", {day: "numeric", month: "short"});
    const linea = (q, cls) => q.length > 1 ? `<polyline class="${cls}" points="${suave(q).map(p => `${X(p.t).toFixed(1)},${Y(p.fs).toFixed(1)}`).join(" ")}"></polyline>` : "";
    const dias = n => { const o = []; for (let t = t0; t <= ymax; t += n * 86400) o.push(t); return o; };
    const paso = Math.max(1, Math.round((ymax - ymin) / 86400 / 4));
    const ejeX = dias(Math.max(1, Math.round((t1 - t0) / 86400 / 7))).filter(t => t <= t1);
    const ejeY = dias(paso);
    const dec = (L.decisiones ?? []).filter(d => d.t >= t0 && d.t <= t1);
    const ancho = document.querySelector(".mon-lg-caja")?.clientWidth || 1300, umbral = 12 / ancho * (t1 - t0);
    const grupos = []; for (const d of dec) { const g = grupos.at(-1); if (g && d.t - g.ult <= umbral) { g.items.push(d); g.ult = d.t; } else grupos.push({items: [d], ult: d.t}); }
    for (const g of grupos) { g.n = g.items.length; g.t = g.items.reduce((a, d) => a + d.t, 0) / g.n; const ts = new Set(g.items.map(d => d.tipo ?? "local")); g.tipo = ts.size === 1 ? [...ts][0] : "mixto"; }
    const pts = [...rec.map(p => ({...p, rec: 1})), ...viv].sort((a, b) => a.t - b.t);
    const paso2 = Math.max(1, Math.floor(pts.length / 300));
    const zonas = pts.filter((_, i) => i % paso2 === 0).map(p => `<rect x="${(X(p.t) - 3).toFixed(1)}" y="0" width="6" height="${H}" fill="transparent"><title>${F(p.t)}${p.rec ? " (reconstruido)" : ""}
fin previsto ${F(p.fa)} · en ${num((p.fa - p.t) / 86400, 1)} días
quedaban ${num(p.q)} h de audio · ritmo ${num(p.r ?? ((p.rl ?? 0) + (p.rn ?? 0)), 0)} h/h</title></rect>`).join("");
    const ult = viv.at(-1) ?? rec.at(-1);
    return `<div class="mon-largo"><h6>Fin previsto de lo atrasado, día a día <b>${F(ult.fa)}</b> <em>desde el ${D(t0)}: si baja, se mejora · <button type="button" class="mon-ver">${VER_TODO ? "últimos 5 días" : "ver desde el inicio"}</button></em></h6>
      <div class="mon-lg-caja" title="Trazo claro: reconstruido con la base; oscuro: medido en vivo; ambos suavizados. Discontinua: fin = hoy. Marcas bajo el eje: eventos (verde cambio local, azul nube, naranja mini PC, violeta vast.ai, gris varios tipos); el número es cuántos se agrupan. Pasa el ratón."><div class="mon-lg-y">${ejeY.map(t => `<span style="bottom:${(100 * (t - ymin) / (ymax - ymin)).toFixed(1)}%">${D(t)}</span>`).join("")}</div>
        <svg viewBox="0 0 ${W} ${H}" preserveAspectRatio="none" role="img" aria-label="Fin previsto de lo atrasado a lo largo de los días">
          ${ejeX.map(t => `<line class="rej" x1="${X(t).toFixed(1)}" x2="${X(t).toFixed(1)}" y1="0" y2="${H}"></line>`).join("")}${ejeY.map(t => `<line class="rej" x1="0" x2="${W}" y1="${Y(t).toFixed(1)}" y2="${Y(t).toFixed(1)}"></line>`).join("")}
          <line class="diag" x1="0" y1="${Y(t0)}" x2="${W}" y2="${Y(t1).toFixed(1)}"><title>fin = hoy: por encima, aún queda trabajo</title></line>
          ${linea(rec, "l-rec")}${linea(viv, "l-viv")}${zonas}</svg>
        <div class="mon-lg-dec">${grupos.map(g => `<span class="ev-${g.tipo}${g.n > 1 ? " ev-n" : ""}" style="left:${(100 * (g.t - t0) / (t1 - t0)).toFixed(2)}%" title="${esc(g.items.map(d => `${F(d.t)} · ${d.texto}`).join("\n"))}">${g.n > 1 ? g.n : ""}</span>`).join("")}</div>
        <div class="mon-lg-x">${ejeX.map(t => `<span style="left:${(100 * (t - t0) / (t1 - t0)).toFixed(1)}%">${D(t)}</span>`).join("")}</div></div>
</div>`;
  };
  let HIST = [], tHist = 0, LARGO = null, VER_TODO = false;
  const leerHist = async () => {
    if (Date.now() - tHist < 25000) return;
    tHist = Date.now();
    try { const r = await fetch(`${BASE_MON}/historial.json?t=${Date.now()}`, {cache: "no-store"}); if (r.ok) HIST = await r.json(); } catch (e) {}
    try { const r = await fetch(`${BASE_MON}/historial_largo.json?t=${Date.now()}`, {cache: "no-store"}); if (r.ok) LARGO = await r.json(); } catch (e) {}
  };

  const EUR = v => v == null ? "—" : Number(v).toLocaleString("es-ES", {style: "currency", currency: "EUR", minimumFractionDigits: v < 10 ? 2 : 0, maximumFractionDigits: v < 10 ? 2 : 0});
  const costes = c => {
    if (!c || !c.items) return "";
    const max = Math.max(0.01, ...c.items.map(i => i.mes ?? 0));
    const fila = i => `<li title="${esc(i.nota)}${i.pn ? "\n\nProyección del mes " + EUR(i.proy) + ": " + esc(i.pn) : ""}"><span>${esc(i.nombre)}</span>
          <span class="mon-barra">${i.mes ? `<i style="width:${Math.max(2, Math.round(100 * i.mes / max))}%"></i>` : ""}</span>
          <b>${i.horas ? `${num(i.horas[0])} h · ` : ""}${EUR(i.mes)}</b><em>${esc(i.tipo)}</em></li>`;
    const horas = i => `<p class="mon-cos-horas" title="${esc(i.nota)}"><b>${num(i.horas[0])} h</b> este mes · <b>${num(i.horas[1])} h</b> en total <em>tu tiempo (parcial)</em></p>`;
    const grupo = (g, tit, m, t, p, tip) => `<div><h6 class="mon-cos-h" title="${esc(tip)}">${tit} <b>${EUR(m)}</b> <em>acum. ${EUR(t)} · mes ${EUR(p)}</em></h6>
      <ul class="mon-cos-lista">${c.items.filter(i => i.grupo === g).map(fila).join("")}</ul>${g === "fijos" ? c.items.filter(i => i.grupo === "horas").map(horas).join("") : ""}</div>`;
    return `<div class="mon-costes"><h6 title="Medido: cifra del proveedor o de la base. Estimado: cálculo con las tarifas editables de modelo/costes/. Sin dato: falta un parámetro y no se suma. Pasa el ratón por cada fila para ver su origen y su proyección.">Costes del proyecto · ${esc(c.mes)} <em>(desde ${esc(c.desde || "el inicio")})</em></h6>
      <p class="mon-cos-res"><span><b>${EUR(c.mes_total)}</b> este mes <em>(acum. ${EUR(c.total)})</em></span>
        <span>variables <b>${EUR(c.var_mes)}</b></span><span>fijos <b>${EUR(c.fijos_mes)}</b></span>
        <span title="Fijos: su cuota mensual (X, Claude, amortización). Variables: lo ya gastado más lo previsto, sin extrapolar lo puntual: API = gastado + lotes en vuelo + goteo diario × días restantes; nube = gastado + máquinas encendidas × horas previstas; luz = ritmo del mes. Cada fila lo detalla.">proyección del mes <b>${EUR(c.proy)}</b> <em>(fijos ${EUR(c.proy_fijos)} · variables ${EUR(c.proy_var)})</em></span>
        ${c.eur_h != null ? `<span><b>${EUR(c.eur_h)}</b>/h de audio</span>` : ""}</p>
      <div class="mon-cos-cuerpo">${grupo("variables", "Variables", c.var_mes, c.var_total, c.proy_var, "Dependen del uso: API, nube, electricidad. Proyección = gastado + previsto, sin extrapolar lo puntual.")}${grupo("fijos", "Fijos", c.fijos_mes, c.fijos_total, c.proy_fijos, "Cuota mensual conocida (X, Claude) o repartida (amortización de PC y GPU). Proyección = importe del mes.")}</div>
      ${c.faltan?.length ? `<p class="mon-nota mon-faltan">Sin rellenar en modelo/costes/: ${c.faltan.map(esc).join(" · ")}.</p>` : ""}</div>`;
  };

  // servidores ASR persistentes (procesos/20_transcribir/asr_servidor.py): por GPU, un carril whisper y otro voces
  const asr = a => {
    if (!a?.length) return `<p class="mon-vacio">Sin servidores ASR</p>`;
    return `<ul class="mon-nube mon-mp">${a.map(x => { const c = x.en_curso, v = x.viva;
      const info = !v ? "parado" : c ? `${esc(c.pieza ?? "pieza")}${c.min ? ` · ${c.min} min` : ""} · ${c.para === "Retranscripción" ? "retranscripción" : "cola"} · ${c.segundos} s${c.largo ? " ¿largo?" : ""}` : "libre";
      return `<li title="${x.hechos} hechos${x.fallidos ? ` · ${x.fallidos} fallidos` : ""} · ${num(x.audio_h, 1)} h de audio · en cola ${x.en_cola}"><span class="mon-punto ${v ? (c ? "vivo" : "") : "apagado"}"></span><b>GPU ${x.gpu} ${esc(x.carril)}</b>`
        + `<span class="mon-maq">${x.x_tiempo_real ? `×${num(x.x_tiempo_real)} · ` : ""}<em>${info}</em></span></li>`; }).join("")}</ul>`;
  };

  const pintar = (caja, d) => {
    if (!d) { caja.innerHTML = `<p class="mon-vacio">El monitor no responde (procesos/90_mantener/monitor.py parado).</p>`; return; }
    caja.innerHTML = `
      ${d.avisos?.some(a => a.tipo !== "espera") ? `<ul class="mon-avisos">${d.avisos.filter(a => a.tipo !== "espera").map(a => `<li title="${esc(a.tip ?? "")}">${esc(a.texto)}</li>`).join("")}</ul>` : ""}
      ${d.avisos?.some(a => a.tipo === "espera") ? `<ul class="mon-avisos mon-espera" style="opacity:.75">${d.avisos.filter(a => a.tipo === "espera").map(a => `<li title="${esc(a.tip ?? "")}" style="border-left-color:var(--bs-gray-500,#999);background:none">${esc(a.texto)}</li>`).join("")}</ul>` : ""}
      <div class="mon-graficas">${equipo(d.equipo)}<div class="mon-gpus2">${cpuCuadro(d.equipo, d.cpu_top)}${d.gpus.map(gpu).join("")}</div></div>
      <div class="mon-rejilla"><div>${largo(LARGO, d.generado)}
          <h6 title="Trabajando: GPU locales y máquinas de la nube; las fechas se recalculan cada 30 s y al encenderse o apagarse una máquina.">Cuándo acaba cada trabajo</h6>${plan(d.plan)}</div></div>
      ${costes(d.costes)}
      <div class="mon-cuatro">
        <div class="${sec("colas")}"><h6>Colas de trabajo</h6>${colas(d.colas)}</div>
        <div class="${sec("nube")}"><h6>Nube</h6>${nube(d.nube, d.vast)}</div>
        <div><h6>Mini PC</h6>${minipc(d.minipc)}</div>
      </div>
      <details class="mon-regs"><summary>Última línea de cada registro</summary>${registros(d.registros)}</details>`;
  };

  // resumen en la propia barra: GPU en uso
  const mini = d => d ? `<span class="mon-punto vivo"></span>${d.gpus.map(g => `GPU${g.i} ${num(g.uso)} %`).join(" · ")}` : "";

  return {
    vivo: leer,
    // Resumen en la barra cada 10 s; el clic abre una ventana modal centrada (<dialog>) con refresco cada 3 s.
    montar(resumen, primero) {
      const dlg = document.createElement("dialog");
      dlg.className = "mon-modal";
      dlg.setAttribute("aria-labelledby", "mon-tit");
      dlg.innerHTML = `<div class="mon-cab"><span class="mon-punto vivo"></span><b id="mon-tit">En directo</b>
          <em>Este ordenador, sus GPU y la nube · <span class="mon-hora"></span>${SECCION ? " · con marco, lo que sirve a esta pestaña" : ""}</em>
          <button type="button" class="mon-cerrar" aria-label="Cerrar monitor" title="Cerrar (Esc)">×</button></div>
        <div class="mon"></div>`;
      document.body.appendChild(dlg);
      const caja = dlg.querySelector(".mon"), hora = dlg.querySelector(".mon-hora");
      let t = null, ult = primero;
      const pinta = d => { const ab = caja.querySelector(".mon-regs")?.open; pintar(caja, d); if (ab) caja.querySelector(".mon-regs").open = true; hora.textContent = d ? "actualizado " + hace(d.generado) : "sin conexión"; };
      const tic = async () => { const d = await leer(); if (dlg.open) await leerHist(); ult = d; if (resumen) resumen.innerHTML = mini(d); if (dlg.open) pinta(d); };
      const ritmo = () => { clearInterval(t); t = setInterval(tic, dlg.open ? 3000 : 10000); if (dlg.open) tic(); };
      const abrir = async () => { if (dlg.open) return; tHist = 0; await leerHist(); pinta(ult); dlg.showModal(); dlg.querySelector(".mon-cerrar").blur(); ritmo(); };
      dlg.addEventListener("close", () => { ritmo(); if (location.hash === "#monitor") history.replaceState(null, "", location.pathname + location.search); });
      dlg.querySelector(".mon-cerrar").addEventListener("click", () => dlg.close());
      dlg.addEventListener("click", e => { if (e.target.closest(".mon-ver")) { VER_TODO = !VER_TODO; pinta(ult); } });
      dlg.addEventListener("click", e => { if (e.target === dlg) dlg.close(); });
      if (resumen) resumen.innerHTML = mini(primero);
      ritmo();
      if (location.hash === "#monitor") abrir();
      return abrir;
    }
  };
})();
