---
title: Blank editor
description: An empty FlowRun editor in your own page
layout: demo.html
---

{% set example %}<div class="flowrun-instance"></div>{% endset %}

# Blank editor

An empty element becomes an editor with an empty program.

## Code

```html
{{ example }}
```

This goes into a page that has the FlowRun files, see [Setup](/#setup).

The editor doesn't save anything by itself: use its download button, or [save from JavaScript](/demos/javascript.html).

## Demo

Click an arrow in the flowchart to add a statement, and click a statement to change it.

{{ example }}
