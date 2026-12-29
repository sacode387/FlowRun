---
title: JavaScript API
description: Create, load, save and style FlowRun editors from your own JavaScript
layout: demo.html
---

{% set example %}<p>
  <button id="reset">Start over</button>
  <span id="status"></span>
</p>
<div id="my-editor" class="flowrun-instance flowrun-manual"></div>

<script>
window.addEventListener("load", () => {
  const storageKey = "flowrun-example-program";

  const theme = FlowRunThemeObj.default
    .withFontName("Courier Prime")
    .withLoopNode(new FlowRunColor("#fde2e4", "#d43627", "#7a0d03")); // fill, border, text

  function onChange(editor) {
    localStorage.setItem(storageKey, editor.json());
    document.getElementById("status").textContent = `Saved "${editor.name()}" in this browser.`;
  }

  new FlowRunEditor(
    document.getElementById("my-editor"),
    theme,
    localStorage.getItem(storageKey), // null opens an empty program
    null,
    onChange
  );

  document.getElementById("reset").onclick = () => {
    localStorage.removeItem(storageKey);
    location.reload();
  };
});
</script>{% endset %}

# JavaScript API

Create the editor yourself when you want to load a program from somewhere, save it, or change the colors.

## Code

```html
{{ example }}
```

This goes into a page that has the FlowRun files, see [Setup](/#setup).

- `flowrun-manual` tells FlowRun not to fill this element by itself.
- Wait for the `load` event, so that the FlowRun scripts are ready.
- To save on your own server, send `editor.json()` with `fetch` in `onChange`.
- Below the demo: all [arguments](#new-flowruneditorelement-theme-programjson-ondraw-onchange), [editor methods](#editor-methods) and [theme](#theme) options.

## Demo

This one saves every change in the browser: change something and reload the page.

{{ example }}

## `new FlowRunEditor(element, theme, programJson, onDraw, onChange)`

Only `element` is required. Pass `null` for anything you want to skip.

| Argument | Meaning |
|---|---|
| `element` | the element to fill. Its [class names](/#class-names) work as usual |
| `theme` | flowchart font and colors |
| `programJson` | the program, as a JSON string. When it's `null`, the text inside the element is used |
| `onDraw` | called with the editor every time the flowchart is drawn, not only the first time |
| `onChange` | called with the editor when the program changes |

It throws an error if the program is not valid. The [link example](/demos/link.html) shows how to handle that.

## Editor methods

| Method | Returns |
|---|---|
| `json()` | the program as a JSON string |
| `name()` | the program's name |
| `codeText()` | generated code, in the selected language |
| `funDOT()` | the current function's flowchart in Graphviz DOT format |
| `revision()` | a number that grows with every change |

## Theme

Start from `FlowRunThemeObj.default`. Every method returns a new theme, so you can chain them:

- `withFontName("...")`
- statement colors, each taking a `new FlowRunColor(fill, border, text)`: `withStartEndNode`, `withDeclareNode`, `withAssignNode`, `withIoNode`, `withLoopNode` (also used for If), `withCallNode`, `withCommentNode`
- other colors, each taking a CSS color: `withFontColor`, `withEdgeColor`, `withTrueLabelColor`, `withFalseLabelColor`

The colors of the panels and menus are CSS variables, listed at the top of `flowrun.css`.
