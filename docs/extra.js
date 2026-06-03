document.addEventListener("DOMContentLoaded", function () {

  // ---------------------------------------------------------------------------
  // 0) Ensure progress bar exists
  // ---------------------------------------------------------------------------
  if (!document.getElementById("progress-bar")) {
    const bar = document.createElement("div");
    bar.id = "progress-bar";
    document.body.appendChild(bar);
  }

  // ---------------------------------------------------------------------------
  // 1) Native lazy-loading fallback (keep your observer, but prefer native)
  // ---------------------------------------------------------------------------
  document.querySelectorAll("img").forEach(img => {
    if (!img.getAttribute("loading")) img.setAttribute("loading", "lazy");
  });

  // Optional: keep your "img.lazy" swapping behavior if you actively use data-src
  const lazyImages = document.querySelectorAll("img.lazy[data-src]");
  if (lazyImages.length) {
    const imageObserver = new IntersectionObserver((entries, observer) => {
      entries.forEach(entry => {
        if (!entry.isIntersecting) return;
        const img = entry.target;
        img.src = img.dataset.src;
        img.classList.remove("lazy");
        observer.unobserve(img);
      });
    });
    lazyImages.forEach(img => imageObserver.observe(img));
  }

  // ---------------------------------------------------------------------------
  // 2) Progress bar + Back to top
  // ---------------------------------------------------------------------------
  if (!document.getElementById("back-to-top")) {
    const btn = document.createElement("button");
    btn.id = "back-to-top";
    btn.type = "button";
    btn.textContent = "↑ Top";
    btn.addEventListener("click", () => window.scrollTo({ top: 0, behavior: "smooth" }));
    document.body.appendChild(btn);
  }

  const backToTop = document.getElementById("back-to-top");

  window.addEventListener("scroll", function () {
    const docHeight = document.documentElement.scrollHeight - document.documentElement.clientHeight;
    const scrolled = docHeight > 0 ? (window.scrollY / docHeight) * 100 : 0;
    const progressBar = document.getElementById("progress-bar");
    if (progressBar) progressBar.style.width = scrolled + "%";

    if (backToTop) {
      if (window.scrollY > 500) backToTop.classList.add("show");
      else backToTop.classList.remove("show");
    }
  });

  // ---------------------------------------------------------------------------
  // 3) Build a robust custom TOC from headings (h2/h3) if not present
  // ---------------------------------------------------------------------------
  const headings = Array.from(document.querySelectorAll("article h2, article h3"))
    .filter(h => h.id && h.textContent.trim().length > 0);

  if (headings.length) {
    // Create toc container if none exists
    let toc = document.querySelector(".custom-toc");
    if (!toc) {
      toc = document.createElement("nav");
      toc.className = "custom-toc";
      toc.innerHTML = `<div class="toc-title">On this page</div><div class="toc-links"></div>`;
      // Place near article (best-effort). If your template has a right column, adapt here.
      document.body.appendChild(toc);
    }

    const tocLinksWrap = toc.querySelector(".toc-links") || toc;
    tocLinksWrap.innerHTML = "";

    headings.forEach(h => {
      const a = document.createElement("a");
      a.href = `#${h.id}`;
      a.textContent = h.textContent.trim();

      // indent h3
      if (h.tagName.toLowerCase() === "h3") {
        a.style.paddingLeft = "18px";
        a.style.fontSize = "0.90rem";
      }

      tocLinksWrap.appendChild(a);
    });

    const tocLinks = Array.from(tocLinksWrap.querySelectorAll("a"));

    // -------------------------------------------------------------------------
    // 4) ScrollSpy via IntersectionObserver
    // -------------------------------------------------------------------------
    const headingObserverOptions = {
      root: null,
      rootMargin: "0px 0px -70% 0px",
      threshold: 0
    };

    const headingObserver = new IntersectionObserver((entries) => {
      entries.forEach(entry => {
        if (!entry.isIntersecting) return;

        const visibleId = entry.target.id;
        tocLinks.forEach(link => {
          link.classList.toggle("active", link.getAttribute("href") === `#${visibleId}`);
        });
      });
    }, headingObserverOptions);

    headings.forEach(h => headingObserver.observe(h));

    // -------------------------------------------------------------------------
    // 5) Anchor offset (if you have a fixed header)
    // -------------------------------------------------------------------------
    tocLinks.forEach(link => {
      link.addEventListener("click", (e) => {
        const targetId = link.getAttribute("href");
        if (!targetId || !targetId.startsWith("#")) return;

        const el = document.querySelector(targetId);
        if (!el) return;

        e.preventDefault();
        const headerOffset = 80; // adjust if your navbar height differs
        const elementPosition = el.getBoundingClientRect().top + window.scrollY;
        const offsetPosition = elementPosition - headerOffset;

        window.scrollTo({ top: offsetPosition, behavior: "smooth" });
      });
    });
  }

});
