import scala.scalajs.js
import org.scalajs.dom
import org.scalajs.dom.ext.*
import org.scalajs.dom.document
import scalatags.JsDom.all.*

import dev.sacode.flowrun.*

@main def start(): Unit =
  // addEventListener, so that the host page can still use window.onload
  dom.window.addEventListener("load", (_: dom.Event) => {

    val theme = FlowRunTheme.default.withFontName("Courier Prime")
    // "flowrun-manual" instances are mounted by the page's own JS, with `new FlowRunEditor(..)`
    val flowRunEditors = document.querySelectorAll(".flowrun-instance:not(.flowrun-manual)")
    for elem <- flowRunEditors do
      val mountElem = elem.asInstanceOf[dom.html.Element]
      val flowRunEditor: FlowRunEditor = FlowRunEditor(
        theme = theme,
        mountElem = mountElem,
        mountCallback = { fr =>
          // JSON text is hidden
          // only when program is mounted then we show that DIV
          mountElem.classList.remove("flowrun--hidden")
        }
      )
    end for
  })
