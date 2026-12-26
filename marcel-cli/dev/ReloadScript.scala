package marcel.cli.dev

/** Reloads an open page when `marcel dev` serves new code, and shows build errors on it. */
object ReloadScript:
  /** Where the page finds the [[DevState]], under the app's web directory. */
  val StatePath = "assets/marcel-dev/state.json"

  private val source = s"""
(function () {
  var served;
  var box;
  function show(text) {
    if (!text) { if (box) { box.remove(); box = null; } return; }
    if (!box) {
      box = document.createElement("pre");
      box.setAttribute("data-marcel-dev", "");
      box.style.cssText = "position:fixed;inset:auto 0 0 0;max-height:60vh;overflow:auto;margin:0;" +
        "padding:16px;background:#1c1917;color:#fecaca;font:13px/1.5 monospace;" +
        "white-space:pre-wrap;z-index:2147483647";
      document.documentElement.appendChild(box);
    }
    box.textContent = text;
  }
  function check() {
    fetch("/$StatePath", { cache: "no-store" })
      .then(function (response) { return response.json(); })
      .then(function (state) {
        if (served === undefined) served = state.served;
        if (state.served !== served) { location.reload(); return; }
        var failed = state.outcome.Failed;
        show(failed && failed.problems.map(function (problem) {
          return problem.output;
        }).join("\\n\\n"));
      })
      .catch(function () {})
      .then(function () { setTimeout(check, 1000); });
  }
  check();
})();
"""

  /** The script on one line, so the page's code keeps its line numbers. */
  val line: String = source.linesIterator.map(_.trim).mkString(" ")

  def prependedTo(pageScript: String): String = line + pageScript
