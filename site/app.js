(() => {
  const config = Object.assign(
    { name: "", secondsPerSlide: 15, staleAfterDays: 45, refreshMinutes: 15 },
    window.DISPLAY_CONFIG
  );
  const options = new URLSearchParams(location.search);
  const seconds = Math.max(5, Number(options.get("seconds")) || config.secondsPerSlide);
  const fixedSlide = options.get("slide");
  const previewTag = options.get("tag") === "1";
  const stage = document.getElementById("stage");
  const colors = { blue: "#7FB2FF", gray: "#B4C0D0", orange: "#FFA057", white: "#FFFFFF" };
  const shades = [null, "#2C4A8F", "#4C73CF", "#8DB1F7", "#E3ECFF"];
  const loadedOn = easternToday();
  let counties = [];
  let slides = [];
  let current = 0;
  let paused = false;
  let shown = "";
  let timer;
  let idleTimer;

  function easternToday() {
    return new Date().toLocaleDateString("en-CA", { timeZone: "America/New_York" });
  }

  function showDate(iso, format) {
    return new Date(iso + "T12:00:00Z").toLocaleDateString("en-US", { ...format, timeZone: "UTC" });
  }

  function age(iso) {
    return (Date.parse(easternToday() + "T00:00:00Z") - Date.parse(iso + "T00:00:00Z")) / 864e5;
  }

  function add(parent, tag, name, text) {
    const node = document.createElement(tag);
    if (name) node.className = name;
    if (text !== undefined) node.textContent = text;
    parent.append(node);
    return node;
  }

  function drawing(parent, box, name) {
    const svg = document.createElementNS("http://www.w3.org/2000/svg", "svg");
    svg.setAttribute("viewBox", box);
    svg.setAttribute("aria-hidden", "true");
    if (name) svg.setAttribute("preserveAspectRatio", name);
    parent.append(svg);
    return svg;
  }

  function path(svg, d, attributes) {
    const node = document.createElementNS("http://www.w3.org/2000/svg", "path");
    node.setAttribute("d", d);
    Object.entries(attributes).forEach(([key, value]) => node.setAttribute(key, value));
    svg.append(node);
  }

  function drawChart(parent, slide) {
    const chart = slide.chart;
    const { min, max, ticks } = chart.scale;
    const height = (value) => ((max - value) / (max - min)) * 100;
    const box = add(parent, "div", "chart");
    box.setAttribute("role", "img");
    box.setAttribute("aria-label", `${slide.title}. ${slide.label}: ${slide.big}. ${slide.text}`);
    ticks.forEach((tick) => {
      const line = add(box, "div", "grid");
      line.style.top = height(tick.at) + "%";
      add(line, "span", "", tick.text);
    });
    chart.x.forEach((tick) => {
      const label = add(box, "span", "tick", tick.text);
      label.style.left = tick.at * 100 + "%";
      if (tick.align === "center") label.style.transform = "translateX(-50%)";
      if (tick.align === "right") label.style.transform = "translateX(-100%)";
    });
    const svg = drawing(box, "0 0 100 100", "none");
    if (chart.kind === "bar") {
      const step = 100 / chart.values.length;
      const bars = { "#3F5F9E": "", "#7FB2FF": "" };
      chart.values.forEach((value, i) => {
        if (value === null) return;
        const color = chart.highlight[i] ? "#7FB2FF" : "#3F5F9E";
        const left = (i + 0.14) * step;
        bars[color] += `M${left} 100H${left + step * 0.72}V${height(value)}H${left}Z`;
      });
      Object.entries(bars).forEach(([color, d]) => path(svg, d, { fill: color }));
      return;
    }
    const labels = [];
    chart.series.forEach((series) => {
      let d = "";
      let drawingLine = false;
      let last = null;
      series.values.forEach((value, i) => {
        if (value === null) {
          drawingLine = false;
          return;
        }
        d += `${drawingLine ? "L" : "M"}${(i / (series.values.length - 1)) * 100} ${height(value)}`;
        drawingLine = true;
        last = value;
      });
      path(svg, d, {
        fill: "none", stroke: colors[series.color], "stroke-width": 7,
        "vector-effect": "non-scaling-stroke", "stroke-linejoin": "round", "stroke-linecap": "round"
      });
      if (series.name) labels.push({ name: series.name, color: colors[series.color], top: height(last) });
    });
    if (!labels.length) return;
    box.classList.add("named");
    labels.sort((a, b) => a.top - b.top);
    const space = 8.5;
    labels.forEach((label, i) => {
      if (i) label.top = Math.max(label.top, labels[i - 1].top + space);
    });
    const over = labels[labels.length - 1].top - 100;
    if (over > 0) {
      labels[labels.length - 1].top = 100;
      for (let i = labels.length - 2; i >= 0; i--) {
        labels[i].top = Math.min(labels[i].top, labels[i + 1].top - space);
      }
    }
    labels.forEach((label) => {
      const node = add(box, "span", "name-label", label.name);
      node.style.top = label.top + "%";
      node.style.color = label.color;
    });
  }

  const draw = {
    chart(body, slide) {
      const stat = add(body, "div", "stat");
      const big = add(stat, "strong", "big", slide.big);
      big.style.fontSize = Math.min(210, Math.floor(1010 / Math.max(slide.big.length, 1))) + "px";
      add(stat, "span", "label", slide.label);
      add(stat, "span", "text", slide.text);
      drawChart(body, slide);
    },
    table(body, slide) {
      const table = add(body, "table");
      const head = add(add(table, "thead"), "tr");
      [["Measure", "56%"], ["Massachusetts", "24%"], ["United States", "20%"]].forEach(([text, width]) => {
        const cell = add(head, "th", "", text);
        cell.scope = "col";
        cell.style.width = width;
      });
      const rows = add(table, "tbody");
      slide.rows.forEach((row) => {
        const line = add(rows, "tr");
        const label = add(line, "th", "", row.label);
        label.scope = "row";
        add(label, "small", "", row.period);
        add(line, "td", "ma", row.ma);
        add(line, "td", "", row.us);
      });
    },
    map(body, slide) {
      const box = add(body, "div", "map");
      box.setAttribute("role", "img");
      box.setAttribute("aria-label", "Unemployment by county: " + slide.counties.map((c) => `${c.name} ${c.value}%`).join(", "));
      const svg = drawing(box, "0 0 760 470");
      counties.forEach((county) => {
        const value = slide.counties.find((c) => c.name === county.name);
        if (!value) return;
        path(svg, county.path, { fill: shades[value.shade], stroke: "#0E1524", "stroke-width": 2 });
        const label = add(box, "span", "", value.value);
        label.style.left = county.left + "%";
        label.style.top = county.top + "%";
        const outside = ["Suffolk", "Barnstable", "Nantucket", "Dukes"].includes(county.name);
        label.style.color = value.shade >= 3 && !outside ? "#0E1524" : "#FFFFFF";
      });
      const key = add(body, "div", "key");
      const words = add(key, "p");
      words.append(slide.highest.name + ": ");
      add(words, "strong", "ma", slide.highest.value);
      add(words, "br");
      words.append(slide.lowest.name + ": ");
      add(words, "strong", "", slide.lowest.value);
      const legend = add(key, "ul");
      slide.legend.forEach((entry) => {
        const item = add(legend, "li");
        add(item, "i").style.background = shades[entry.shade];
        item.append(entry.text);
      });
    },
    bars(body, slide) {
      const box = add(body, "div", "bars");
      const values = slide.bars.map((bar) => bar.value);
      const low = Math.min(0, ...values);
      const high = Math.max(0, ...values);
      const span = high - low || 1;
      const zero = (-low / span) * 100;
      slide.bars.forEach((bar) => {
        const row = add(box, "div", bar.focus ? "bar focus" : "bar");
        const name = add(row, "span", "", bar.city + " ");
        add(name, "small", "", bar.agency);
        const track = add(row, "span", "track");
        track.setAttribute("aria-hidden", "true");
        const mark = add(track, "i");
        const width = (Math.abs(bar.value) / span) * 100;
        mark.style.width = width + "%";
        mark.style.left = (bar.value < 0 ? zero - width : zero) + "%";
        add(track, "b").style.left = zero + "%";
        add(row, "strong", "", bar.text);
      });
    },
    research(body, slide) {
      const list = add(body, "div", "papers");
      slide.items.forEach((item) => {
        const paper = add(list, "div");
        add(paper, "span", "", item.month);
        add(paper, "strong", "", item.title);
      });
      const scan = add(body, "div", "scan");
      const code = add(scan, "img");
      code.src = "qr.svg";
      code.alt = "QR code for the UMass Donahue Institute publications page";
      add(scan, "span", "", "Scan to read");
    },
    calendar(body, slide) {
      const list = add(body, "div", "dates");
      const today = easternToday();
      const rows = slide.rows.filter((row) => row.date >= today).slice(0, 5);
      rows.forEach((row) => {
        const line = add(list, "div");
        add(line, "strong", "", showDate(row.date, { weekday: "short", month: "short", day: "numeric" }));
        const name = add(line, "span", "", row.name);
        add(name, "small", "", row.about);
      });
      if (!rows.length) add(list, "p", "", "The next release dates have not been loaded.");
    }
  };

  function drawSlide(slide) {
    const section = add(stage, "section", "slide");
    section.dataset.id = slide.id;
    add(section, "h1", "", slide.title);
    draw[slide.type](add(section, "div", "body"), slide);
    const foot = add(section, "div", "foot");
    const first = add(foot, "div");
    add(first, "span", "source", "Source: " + slide.source);
    const date = slide.updated_text || showDate(slide.updated, { month: "short", day: "numeric", year: "numeric" });
    add(first, "span", "", `${slide.updated_label} ${date}`);
    if (previewTag || age(slide.updated) >= config.staleAfterDays) {
      add(first, "strong", "tag", `Not updated in ${config.staleAfterDays}+ days`);
    }
    if (slide.sample) add(first, "strong", "tag sample", "Sample data");
    const last = add(foot, "div", "last");
    add(last, "span", "", slide.note);
    const link = add(last, "a", "name", config.name || "About");
    link.href = "about.html";
    link.tabIndex = -1;
    return section;
  }

  function show(index) {
    const sections = [...stage.querySelectorAll(".slide")];
    if (!sections.length) return;
    current = (index + sections.length) % sections.length;
    sections.forEach((section, i) => {
      section.classList.toggle("on", i === current);
      section.setAttribute("aria-hidden", String(i !== current));
    });
    stage.querySelectorAll(".progress i").forEach((bar, i) => bar.classList.toggle("on", i === current));
  }

  function build() {
    const active = slides[current]?.id;
    stage.replaceChildren();
    const usable = [];
    slides.forEach((slide) => {
      try {
        drawSlide(slide);
        usable.push(slide);
      } catch (error) {
        console.error("Slide skipped:", slide.id, error);
        if (stage.lastElementChild?.dataset.id === slide.id) stage.lastElementChild.remove();
      }
    });
    slides = usable;
    const progress = add(stage, "div", "progress");
    progress.setAttribute("aria-hidden", "true");
    slides.forEach(() => add(progress, "i"));
    const wanted = slides.findIndex((slide) => slide.id === (fixedSlide || active));
    show(Math.max(wanted, 0));
  }

  async function getJson(address) {
    const response = await fetch(address, { cache: "no-cache" });
    if (!response.ok) throw new Error(`${address}: ${response.status}`);
    return response.json();
  }

  async function refresh() {
    try {
      const data = await getJson("data/display.json");
      const next = JSON.stringify(data.slides) + easternToday();
      if (!data.slides?.length || next === shown) return;
      slides = data.slides;
      build();
      shown = next;
    } catch (error) {
      console.error("Keeping the last data:", error);
      const day = shown.slice(-10);
      if (shown && day !== easternToday()) {
        build();
        shown = shown.slice(0, -10) + easternToday();
      }
      if (!shown) {
        stage.replaceChildren();
        add(stage, "p", "message", "Waiting for data. The display will retry shortly.");
        setTimeout(refresh, 30000);
      }
    }
  }

  async function reloadDaily() {
    if (loadedOn === easternToday() || new Date().getHours() < 4) return;
    try {
      const response = await fetch("index.html", { cache: "no-store" });
      if (response.ok && response.headers.get("x-from-cache") !== "yes") location.reload();
    } catch (error) {
      console.error("Offline, so the page was not reloaded.");
    }
  }

  function restart() {
    clearInterval(timer);
    if (!fixedSlide && !paused) timer = setInterval(() => show(current + 1), seconds * 1000);
  }

  function fit() {
    const scale = Math.min(innerWidth / 1920, innerHeight / 1080);
    stage.style.transform = `scale(${scale}) translate(-50%, -50%)`;
  }

  function wake() {
    stage.classList.remove("idle");
    clearTimeout(idleTimer);
    idleTimer = setTimeout(() => stage.classList.add("idle"), 3000);
  }

  addEventListener("resize", fit);
  addEventListener("mousemove", wake);
  addEventListener("keydown", (event) => {
    if (event.key === "ArrowRight") show(current + 1);
    else if (event.key === "ArrowLeft") show(current - 1);
    else if (event.key === " ") paused = !paused;
    else return;
    event.preventDefault();
    restart();
  });

  async function start() {
    fit();
    wake();
    if ("serviceWorker" in navigator) navigator.serviceWorker.register("sw.js").catch(console.error);
    try {
      counties = await getJson("counties.json");
    } catch (error) {
      console.error(error);
    }
    await refresh();
    restart();
    setInterval(refresh, config.refreshMinutes * 60000);
    setInterval(reloadDaily, 10 * 60000);
  }

  start();
})();
