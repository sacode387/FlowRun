---
title: Restricted
description: Give a flowchart exercise, and limit which statements can be used
layout: demo.html
---

{% set example %}<style>
  /* no loops in the "add statement" menu, and no pasting */
  .flowrun-context-menu > .flowrun-add-while,
  .flowrun-context-menu > .flowrun-add-do-while,
  .flowrun-context-menu > .flowrun-add-for,
  .flowrun-context-menu > .flowrun-paste-stmt {
    display: none;
  }
</style>
<div class="flowrun-instance flowrun-restricted flowrun--hidden">
{
  "id": "restricted-larger",
  "name": "Larger number",
  "config": { "lang": "java" },
  "main": {
    "rawId": "main", "name": "main", "parameters": [], "tpe": "Void",
    "statements": [
      { "@type": "Begin", "id": "restricted_1" },
      { "@type": "Comment", "id": "restricted_2", "text": "TODO: print the larger number" },
      { "@type": "Declare", "id": "restricted_3", "name": "a", "tpe": "Integer" },
      { "@type": "Declare", "id": "restricted_4", "name": "b", "tpe": "Integer" },
      { "@type": "Input", "id": "restricted_5", "name": "a" },
      { "@type": "Input", "id": "restricted_6", "name": "b" },
      { "@type": "Return", "id": "restricted_7" }
    ]
  }
}
</div>{% endset %}

# Restricted

For exercises: visitors finish the program that you started.

## Code

```html
{{ example }}
```

This goes into a page that has the FlowRun files, see [Setup](/#setup).

- `flowrun-restricted` removes the **Load from file** and **Paste Source** buttons, so the program can be changed but not replaced.
- The CSS hides statements from the menu that opens when you click an arrow. The menu is shared, so this applies to every editor on the page.

## Statements you can hide

`.flowrun-add-declare`, `.flowrun-add-assign`, `.flowrun-add-input`, `.flowrun-add-output`, `.flowrun-add-if`,
`.flowrun-add-while`, `.flowrun-add-do-while`, `.flowrun-add-for`, `.flowrun-add-call`, `.flowrun-add-comment`,
and `.flowrun-paste-stmt` for pasting a copied statement.

Hide them with CSS, and don't delete them from the `<template>`: the editor needs all of its elements to start.

These limits guide people, but they are not a security feature. Anyone who knows the browser's developer tools can get around them, so check the submitted program if it matters.

## Demo

You have to print the larger of two numbers, and you can't use loops.

{{ example }}
