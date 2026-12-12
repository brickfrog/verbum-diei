(() => {
  "use strict";

  const date = new URLSearchParams(location.search).get("date");
  if (/^\d{4}-\d{2}-\d{2}$/.test(date)) {
    location.replace(document.querySelector("main").dataset.assetPrefix + "d/" + date + "/" + location.hash);
    return;
  }

  const formatter = new Intl.DateTimeFormat("en-US", { dateStyle: "long", timeZone: "UTC" });
  for (const time of document.querySelectorAll("time[datetime]")) {
    time.textContent = formatter.format(new Date(time.dateTime + "T00:00:00Z"));
  }

  const calendar = document.querySelector("details");
  if (calendar) {
    document.addEventListener("keydown", event => {
      if (event.key === "Escape" && calendar.open) {
        calendar.open = false;
        calendar.querySelector("summary").focus();
      }
    });
    for (const event of ["click", "focusin"]) {
      document.addEventListener(event, e => {
        if (!calendar.contains(e.target)) calendar.open = false;
      });
    }
  }

  // The stations are evenly spaced for touch. The sun follows local time
  // between them until the reader chooses a particular office.
  function enhanceHours(container) {
    const cards = Array.from(container.querySelectorAll(".hour-card"));
    if (!cards.length) return;
    const minutes = cards.map(card => 60 * Number(card.dataset.hourLocal) + Number(card.dataset.minuteLocal));
    const clock = document.createElement("div");
    clock.className = "clock";
    clock.innerHTML = `<svg viewBox="0 0 480 100" aria-hidden="true">
      <path d="M0 81 Q240 -39 480 81" fill="none" stroke="currentColor"/>
      <g class="sun"><circle r="15" fill="none" stroke="#bc8532" stroke-width="6" stroke-dasharray="1 3.7124"/>
        <circle r="9" stroke="#944824" fill="#e6b440"/><circle r="6" fill="#f7d579"/></g>
    </svg><div class="stations" role="group" aria-label="Prayer hours"></div>`;
    const stations = clock.querySelector(".stations");
    const sun = clock.querySelector(".sun");
    const point = x => `translate(${x} ${21 + 60 * (x / 240 - 1) ** 2})`;
    const step = 480 / Math.max(1, cards.length - 1);
    clock.style.setProperty("--count", cards.length);
    let selection = null;
    let current = 0;
    const buttons = cards.map((card, i) => {
      const button = document.createElement("button");
      button.textContent = card.querySelector(".label").textContent;
      button.title = card.querySelector(".time").textContent;
      button.setAttribute("aria-controls", container.id);
      const dot = document.createElementNS("http://www.w3.org/2000/svg", "circle");
      dot.setAttribute("transform", point(i * step));
      dot.setAttribute("r", "4");
      dot.setAttribute("class", "dot");
      sun.before(dot);
      dot.addEventListener("click", () => button.click());
      button.onclick = () => {
        selection = i === current ? null : i;
        refresh();
      };
      stations.append(button);
      return button;
    });

    function refresh() {
      const now = new Date();
      const minute = now.getHours() * 60 + now.getMinutes();
      current = Math.max(0, minutes.findLastIndex(start => start <= minute));
      if (current === selection) selection = null;
      const active = selection ?? current;
      const interval = minutes[current + 1] - minutes[current];
      const progress = interval > 0 && selection === null ? (minute - minutes[current]) / interval : 0;
      sun.setAttribute("transform", point((active + Math.max(0, progress)) * step));
      buttons.forEach((button, i) => {
        button.setAttribute("aria-pressed", i === active);
        button.setAttribute("aria-current", i === current ? "time" : "false");
        cards[i].hidden = i !== active;
      });
    }
    refresh();
    container.before(clock);
    setInterval(refresh, 60000);
  }

  const hours = document.getElementById("hours-cards");
  if (hours) enhanceHours(hours);

  // Commentary can refer to several verses beyond the anchor destination.
  let selectedNote;
  function highlight() {
    if (selectedNote?.hash !== location.hash) selectedNote = null;
    const link = selectedNote || Array.from(document.querySelectorAll(".note-ref")).find(a => a.hash === location.hash);
    const ids = link ? link.dataset.hl.split(" ") : [];
    for (const verse of document.querySelectorAll(".verse")) {
      verse.classList.toggle("highlight", ids.includes(verse.id));
    }
  }
  document.addEventListener("click", event => {
    const link = event.target.closest(".note-ref");
    if (link) {
      selectedNote = link;
      if (link.hash === location.hash) highlight();
    }
  });
  window.addEventListener("hashchange", highlight);
  highlight();
})();
