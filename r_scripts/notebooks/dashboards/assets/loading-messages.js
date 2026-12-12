// Set to false for a deployment with processing stages only.
const enabled = true;
const write = "ZHUNI WRITE.gif";
const cheer = "Zhuni Cheer.gif";
const sing = "Zhuni_sing.png";
const error = "zhuni error.gif";
const messages = [
  { text: "Retrieving the spreadsheet…" },
  { text: "Checking my calculations…", image: write },
  { text: "Consulting the lab notebook…", image: write },
  { text: "Checking the column names…", image: write },
  { text: "Counting everything twice…" },
  { text: "Opening the correct spreadsheet…" },
  { text: "The columns have names!", image: cheer },
  { text: "We have data!", image: cheer },
  { text: "Is this thing on?", image: sing },
  { text: "Reading the results out loud…", image: sing },
  { text: "Asking the data nicely…" },
  { text: "Which tab did I put that in?" },
  { text: "Crying and trying…", image: error, rare: true },
  { text: "I just work here.", rare: true },
  { text: "I was hired to play the recorder.", rare: true }
];

// Draw without replacement within each group. Keep jokes out of live announcements.
const used = new Set();
function pick() {
  const rare = Math.random() < .15;
  const pool = messages.filter(item => Boolean(item.rare) === rare);
  const group = pool.length ? pool : messages;
  if (group.every(item => used.has(item))) group.forEach(item => used.delete(item));
  const choices = group.filter(item => !used.has(item));
  const choice = choices[Math.floor(Math.random() * choices.length)];
  used.add(choice);
  return choice;
}

export function start(bar) {
  if (!enabled || !messages.length) return;
  const caption = document.createElement("div");
  caption.setAttribute("aria-hidden", "true");
  caption.className = "sda-caption";
  bar.prepend(caption);
  function update() {
    const item = pick();
    caption.textContent = item.text;
    bar.style.removeProperty("--sda-image");
    delete bar.dataset.keepFacing;
    if (!item.image || reduced) return;
    // Keep the recorder visible until the selected GIF arrives.
    const image = new Image();
    image.onload = () => {
      if (caption.isConnected && caption.textContent === item.text) {
        bar.style.setProperty("--sda-image", 'url("' + image.src + '")');
        if (item.image === error) bar.dataset.keepFacing = "";
      }
    };
    image.src = new URL(item.image, import.meta.url);
  }
  const reduced = matchMedia("(prefers-reduced-motion: reduce)").matches;
  update();
  const timer = reduced ? null : setInterval(update, 4500);
  return () => {
    clearInterval(timer);
    caption.remove();
    bar.style.removeProperty("--sda-image");
    delete bar.dataset.keepFacing;
  };
}
