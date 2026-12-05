package sikopi.ui

import org.scalajs.dom.document

object Main:
  def main(args: Array[String]): Unit =
    Option(document.getElementById("app")).foreach { root =>
      root.textContent = "SIKOPI siap."
    }
