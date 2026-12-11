// Keep the original document readable when JavaScript is unavailable.
function enableSectionNavigation() {
  const sections = [...document.querySelectorAll(".section")];
  if (!sections.length) return;
  const hero = document.querySelector(".hero");
  const menu = document.createElement("nav");
  menu.className = "section-menu";
  menu.setAttribute("aria-label", "Sections");
  for (const section of sections) {
    const link = document.createElement("a");
    link.href = "#" + section.id;
    link.textContent = section.querySelector("h2").textContent;
    if (menu.childElementCount) {
      const separator = document.createElement("span");
      separator.textContent = "/";
      separator.setAttribute("aria-hidden", "true");
      menu.append(separator);
    }
    menu.append(link);
  }
  const home = document.createElement("a");
  home.href = "#home";
  home.className = "home-link";
  home.textContent = "← Soumil Hooda";
  hero.querySelector(".hero-links").before(menu);
  hero.after(home);
  function display(moveFocus) {
    const active = sections.find(section => "#" + section.id === location.hash);
    hero.hidden = Boolean(active);
    home.hidden = !active;
    for (const section of sections) section.hidden = section !== active;
    if (moveFocus) {
      const target = active ? active.querySelector("h2") : menu.querySelector("a");
      target.focus({preventScroll: true});
      window.scrollTo(0, 0);
    }
  }
  window.addEventListener("hashchange", () => display(true));
  display(false);
}

enableSectionNavigation();
