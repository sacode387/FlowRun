---
title: Read-only
description: Show a flowchart that can be run, but not changed
layout: demo.html
---

{% set example %}<div class="flowrun-instance flowrun-readonly flowrun--hidden">
{
  "id": "readonly-fibonacci",
  "name": "Fibonacci",
  "config": { "lang": "scala", "showFunctions": true, "showGenCode": true },
  "main": {
    "rawId": "main", "name": "main", "parameters": [], "tpe": "Void",
    "statements": [
      { "@type": "Begin", "id": "readonly_1" },
      { "@type": "Output", "id": "readonly_2", "value": "fib(16)", "newline": true },
      { "@type": "Return", "id": "readonly_3" }
    ]
  },
  "functions": [{
    "rawId": "readonly_fib", "name": "fib", "tpe": "Integer",
    "parameters": [{ "id": "readonly_n", "name": "n", "tpe": "Integer" }],
    "statements": [
      { "@type": "Begin", "id": "readonly_4" },
      { "@type": "Declare", "id": "readonly_5", "name": "a", "tpe": "Integer", "initValue": "0" },
      { "@type": "Declare", "id": "readonly_6", "name": "b", "tpe": "Integer", "initValue": "1" },
      { "@type": "Declare", "id": "readonly_7", "name": "res", "tpe": "Integer", "initValue": "n" },
      { "@type": "While", "id": "readonly_8", "condition": "n &gt; 1", "body": {
        "id": "readonly_9",
        "statements": [
          { "@type": "Assign", "id": "readonly_10", "name": "res", "value": "a + b" },
          { "@type": "Assign", "id": "readonly_11", "name": "a", "value": "b" },
          { "@type": "Assign", "id": "readonly_12", "name": "b", "value": "res" },
          { "@type": "Assign", "id": "readonly_13", "name": "n", "value": "n - 1" }
        ]
      } },
      { "@type": "Return", "id": "readonly_14", "maybeValue": "res" }
    ]
  }]
}
</div>{% endset %}

# Read-only

For articles, documentation and tutorials.
Visitors can run the program, step through it, set breakpoints and look at every function, but they can't change it.

## Code

Add the `flowrun-readonly` class to an [embedded program](/demos/embed.html):

```html
{{ example }}
```

This goes into a page that has the FlowRun files, see [Setup](/#setup).

Visitors can still download the program. To remove that button too, see [Hide buttons](/demos/layout.html#hide-buttons).

## Demo

{{ example }}
