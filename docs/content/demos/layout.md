---
title: Panels and layout
description: Choose which FlowRun panels and buttons are visible
layout: demo.html
---

{% set program %}{
  "id": "PREFIX-square",
  "name": "Square",
  "config": { "lang": "javascript" },
  "main": {
    "rawId": "main", "name": "main", "parameters": [], "tpe": "Void",
    "statements": [
      { "@type": "Begin", "id": "PREFIX_1" },
      { "@type": "Output", "id": "PREFIX_2", "value": "square(7)", "newline": true },
      { "@type": "Return", "id": "PREFIX_3" }
    ]
  },
  "functions": [{
    "rawId": "PREFIX_square", "name": "square", "tpe": "Integer",
    "parameters": [{ "id": "PREFIX_x", "name": "x", "tpe": "Integer" }],
    "statements": [
      { "@type": "Begin", "id": "PREFIX_4" },
      { "@type": "Return", "id": "PREFIX_5", "maybeValue": "x * x" }
    ]
  }]
}{% endset %}
{% set hideButtons %}<style>
  .no-export .flowrun-draw-io-btns { display: none; }
</style>{% endset %}

# Panels and layout

An editor has four panels: **f**unctions, **d**iagram, **o**utput and generated **c**ode.
There are two ways to choose which ones are visible.

## Fixed, with a class

The panels stay as you set them, and the settings button is removed.

| Class | Panels |
|---|---|
| `flowrun-layout-d-o` | diagram, output next to it |
| `flowrun-layout-d_o` | diagram, output below it |
| `flowrun-layout-f-d-o` | functions, diagram, output |
| `flowrun-layout-f-d_o` | functions, diagram, output below it |
| `flowrun-layout-d-o_c` | diagram, output, code below the output |

### Diagram and output

```html
<div class="flowrun-instance flowrun-layout-d-o flowrun--hidden"> ...program JSON... </div>
```

<div class="flowrun-instance flowrun-layout-d-o flowrun--hidden">
{{ program | replace("PREFIX", "layout_a") }}
</div>

### Functions, diagram and output

```html
<div class="flowrun-instance flowrun-layout-f-d-o flowrun--hidden"> ...program JSON... </div>
```

<div class="flowrun-instance flowrun-layout-f-d-o flowrun--hidden">
{{ program | replace("PREFIX", "layout_b") }}
</div>

### Diagram, output and code

```html
<div class="flowrun-instance flowrun-layout-d-o_c flowrun--hidden"> ...program JSON... </div>
```

<div class="flowrun-instance flowrun-layout-d-o_c flowrun--hidden">
{{ program | replace("PREFIX", "layout_c") }}
</div>

## Changeable, with the program's config

Without a layout class, the `config` in the [program's JSON](/demos/embed.html) decides what is visible at first.
Visitors can change it with the settings button.

```json
"config": {
  "lang": "python",
  "showFunctions": true,
  "showGenCode": true,
  "showDebugVars": true,
  "showIoBtns": true,
  "useInputPrompt": false,
  "echoEnteredValue": false
}
```

| Setting | Meaning | If left out |
|---|---|---|
| `lang` | language of the generated code: `java`, `javascript`, `python`, `scala`, `c#`, `c++`, `c`, `kotlin`, `php`, `swift` or `ruby` | required |
| `showFunctions` | show the functions panel | `false` |
| `showGenCode` | show the generated code panel | `false` |
| `showDebugVars` | show variables while the program runs | `true` |
| `showIoBtns` | show the import and export buttons | `true` |
| `useInputPrompt` | show a message when the program asks for a value | `false` |
| `echoEnteredValue` | print the entered value in the output | `false` |

A layout class takes over from the four `show...` settings.

## Hide buttons

Hide the import and export buttons with CSS, by adding a class of your own to the element:

```html
{{ hideButtons }}
<div class="flowrun-instance flowrun-readonly flowrun-layout-d_o no-export flowrun--hidden"> ...program JSON... </div>
```

{{ hideButtons }}
<div class="flowrun-instance flowrun-readonly flowrun-layout-d_o no-export flowrun--hidden">
{{ program | replace("PREFIX", "layout_d") }}
</div>

These snippets go into a page that has the FlowRun files, see [Setup](/#setup).
