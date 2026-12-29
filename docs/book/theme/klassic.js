// Colors for the Klassic sources of the Book. mdBook has highlighted the page
// already when this runs, without knowing the language, so do it again here.
// The words are those of editors/vscode/syntaxes/klassic.tmLanguage.json.
(function () {
    'use strict';
    if (!window.hljs) {
        return;
    }
    hljs.registerLanguage('klassic', hljs => {
        const interpolation = { className: 'subst', begin: /#\{/, end: /\}/ };
        const escape = { begin: /\\(?:u\{[0-9A-Fa-f]+\}|u[0-9A-Fa-f]{4}|.)/ };
        const string = {
            className: 'string',
            variants: [
                { begin: /"""/, end: /"""/, contains: [interpolation] },
                { begin: /"/, end: /"/, contains: [escape, interpolation] },
            ],
        };
        const nested = { begin: /\{/, end: /\}/ };
        const number = {
            className: 'number',
            begin: /\b(?:0[xX][0-9A-Fa-f_]+(?:UL|U|L)?|0b[01_]+(?:BY?|UL|U|L)?|[0-9][0-9_]*(?:(?:\.[0-9][0-9_]*)?[eE][+-]?[0-9]+F?|\.[0-9][0-9_]*F?|BY?|UL|U|L)?)\b/,
        };
        const parts = [
            hljs.C_LINE_COMMENT_MODE,
            hljs.C_BLOCK_COMMENT_MODE,
            string,
            number,
            { className: 'meta', begin: /@[A-Za-z_]\w*/ },
            { className: 'keyword', begin: /\btype(?=\s+[A-Z]\w*\s*[<=])/ },
            { className: 'title', begin: /\b[a-z_]\w*(?=\()/, keywords: words() },
            { className: 'type', begin: /'[a-z]\w*|\b[A-Z]\w*/ },
        ];
        nested.contains = [nested, ...parts];
        interpolation.contains = [nested, ...parts];
        interpolation.keywords = nested.keywords = words();
        return { name: 'Klassic', aliases: ['kl'], keywords: words(), contains: parts };
    });

    function words() {
        return {
            keyword:
                'if else then while foreach in match case break continue return cleanup private ' +
                'def val mutable record enum typeclass instance extension theorem axiom rule ' +
                'module import as where trust extern',
            literal: 'true false null',
            built_in: 'this',
        };
    }

    document.querySelectorAll('code.language-klassic, code.language-kl').forEach(block => {
        hljs.highlightBlock(block);
    });
})();
