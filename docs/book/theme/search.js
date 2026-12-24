// Search in the translations of the Book. The index that mdBook builds knows
// only English words: it drops other scripts and cannot tell the words of
// Japanese or Chinese apart. Here every part of the query has to occur in the
// text of a section, which works for all languages.
(function () {
    'use strict';
    if (document.documentElement.lang === 'en' || !window.elasticlunr) {
        return;
    }
    const plain = text => text.normalize('NFKC').toLowerCase();
    const count = (text, part) => text.split(part).length - 1;

    // mdBook shortens what it shows by counting spaces, which some languages lack.
    const excerpt = (body, parts) => {
        const places = parts.map(part => body.toLowerCase().indexOf(part)).filter(place => place >= 0);
        const start = Math.max(0, Math.min(...places, body.length) - 40);
        const from = places.length ? start : 0;
        return (from > 0 ? '… ' : '') + body.slice(from, from + 160);
    };

    window.elasticlunr.Index.load = function (index) {
        const sections = Object.entries(index.documentStore.docs).map(([ref, doc]) => ({
            ref,
            doc,
            title: plain(doc.title),
            text: plain(doc.breadcrumbs + ' ' + doc.body),
        }));
        return {
            search(query) {
                const parts = plain(query).split(/\s+/).filter(Boolean);
                return sections
                    .filter(section => parts.length && parts.every(part => section.text.includes(part)))
                    .map(section => ({
                        ref: section.ref,
                        doc: { ...section.doc, body: excerpt(section.doc.body, parts) },
                        score: parts.reduce((sum, part) =>
                            sum + 20 * count(section.title, part) + count(section.text, part), 0),
                    }))
                    .sort((a, b) => b.score - a.score);
            },
        };
    };
})();
