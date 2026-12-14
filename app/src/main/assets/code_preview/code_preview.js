(function () {
    'use strict';

    function splitHighlightedLines(html) {
        var rawLines = html.replace(/\r\n/g, '\n').replace(/\r/g, '\n').split('\n');
        // Drop a single trailing empty line produced by a trailing newline at EOF.
        if (rawLines.length > 1 && rawLines[rawLines.length - 1] === '') {
            rawLines.pop();
        }

        var openTags = [];
        var result = new Array(rawLines.length);
        var tagRegex = /<(\/?)span(\s[^>]*)?>/gi;

        for (var i = 0; i < rawLines.length; i++) {
            var line = rawLines[i];
            var prefix = openTags.join('');

            tagRegex.lastIndex = 0;
            var match;
            while ((match = tagRegex.exec(line)) !== null) {
                if (match[1] === '/') {
                    if (openTags.length > 0) {
                        openTags.pop();
                    }
                } else {
                    openTags.push(match[0]);
                }
            }

            var suffix = '';
            for (var j = 0; j < openTags.length; j++) {
                suffix += '</span>';
            }

            result[i] = prefix + line + suffix;
        }
        return result;
    }

    function renderCode() {
        var sourceEl = document.getElementById('code-source');
        var container = document.getElementById('code-container');
        if (!sourceEl || !container) {
            return;
        }

        var lang = sourceEl.getAttribute('data-lang') || '';
        var rawCode = sourceEl.textContent || '';
        var highlightedHtml;

        try {
            if (window.hljs && lang && window.hljs.getLanguage(lang)) {
                highlightedHtml = window.hljs.highlight(rawCode, {
                    language: lang,
                    ignoreIllegals: true
                }).value;
            } else {
                highlightedHtml = sourceEl.innerHTML;
            }
        } catch (e) {
            highlightedHtml = sourceEl.innerHTML;
        }

        var lines = splitHighlightedLines(highlightedHtml);
        var htmlParts = ['<table class="code-table hljs"><tbody>'];
        for (var i = 0; i < lines.length; i++) {
            var lineContent = lines[i].length > 0 ? lines[i] : ' ';
            htmlParts.push(
                '<tr class="code-row">' +
                '<td class="line-num" data-line="' + (i + 1) + '"></td>' +
                '<td class="line-code">' + lineContent + '</td>' +
                '</tr>'
            );
        }
        htmlParts.push('</tbody></table>');
        container.innerHTML = htmlParts.join('');
    }

    window.setCodeWrap = function (enabled) {
        if (enabled) {
            document.body.classList.add('wrap');
        } else {
            document.body.classList.remove('wrap');
        }
    };

    if (document.readyState === 'loading') {
        document.addEventListener('DOMContentLoaded', renderCode);
    } else {
        renderCode();
    }
})();
