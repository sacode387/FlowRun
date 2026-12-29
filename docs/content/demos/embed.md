---
title: Embed a program
description: Put your own flowchart program in a web page
layout: demo.html
---

{% set example %}<div class="flowrun-instance flowrun--hidden">
{
  "id": "embed-countdown",
  "name": "Countdown",
  "config": { "lang": "python", "showGenCode": true },
  "main": {
    "rawId": "main", "name": "main", "parameters": [], "tpe": "Void",
    "statements": [
      { "@type": "Begin", "id": "embed_1" },
      { "@type": "Declare", "id": "embed_2", "name": "n", "tpe": "Integer", "initValue": "5" },
      { "@type": "While", "id": "embed_3", "condition": "n &gt; 0", "body": {
        "id": "embed_4",
        "statements": [
          { "@type": "Output", "id": "embed_5", "value": "n", "newline": true },
          { "@type": "Assign", "id": "embed_6", "name": "n", "value": "n - 1" }
        ]
      } },
      { "@type": "Output", "id": "embed_7", "value": "\"Liftoff!\"", "newline": true },
      { "@type": "Return", "id": "embed_8" }
    ]
  }
}
</div>{% endset %}

# Embed a program

Put a program's JSON inside the element, and the editor opens it.

## Code

```html
{{ example }}
```

This goes into a page that has the FlowRun files, see [Setup](/#setup).

## Your own program

1. Draw it in any FlowRun editor, for example the [blank one](/demos/blank.html).
2. Click **Copy Source** above the flowchart.
3. Paste it inside the `<div>`.
4. In the pasted text, replace every `&` with `&amp;`, and then every `<` with `&lt;`. Otherwise the browser can read a condition like `a<b` as an HTML tag.

`flowrun--hidden` hides the JSON until the editor is ready. It also keeps repeated spaces in your texts intact.

## More than one editor

A page can have any number of `flowrun-instance` elements.
Statement `id`s must be different across the whole page, so don't embed two copies of the same program unchanged.

## Demo

{{ example }}
