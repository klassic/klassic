// The recordings of programs: begin with the reader's own system, and play what
// is on the screen, unless the reader wants less motion or has paused it.
(function () {
    'use strict';
    const system = /Mac|iPhone|iPad/.test(navigator.userAgent) ? 'kl-macos'
        : /Linux|Android|X11/.test(navigator.userAgent) ? 'kl-linux'
        : 'kl-windows';
    const own = document.getElementById(system);
    if (own) {
        own.checked = true;
    }
    if (!window.IntersectionObserver || matchMedia('(prefers-reduced-motion: reduce)').matches) {
        return;
    }
    // A video that is not displayed counts as out of sight, so that choosing
    // another system comes here as well.
    const paused = new WeakSet();
    const seen = new WeakSet();
    const observer = new IntersectionObserver(entries => {
        for (const { target, isIntersecting } of entries) {
            if (isIntersecting) {
                seen.add(target);
                if (!paused.has(target)) {
                    target.play().catch(() => {});
                }
            } else {
                seen.delete(target);
                target.pause();
            }
        }
    }, { threshold: 0.4 });
    document.querySelectorAll('.kl-demo video').forEach(video => {
        video.addEventListener('pause', () => {
            if (seen.has(video)) {
                paused.add(video);
            }
        });
        video.addEventListener('play', () => paused.delete(video));
        observer.observe(video);
    });
})();
