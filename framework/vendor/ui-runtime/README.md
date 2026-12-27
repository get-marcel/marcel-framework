# Framework UI runtime

`tailwind-merge` 2.6.0 targets the framework's Tailwind CSS 3.4.19. The build derives
semantic text roles and shadow geometry from the framework Tailwind config; text
colors and shadow colors remain independent. Named `animate-*` utilities replace
other animation utilities.

Run `npm ci && npm run build` here to regenerate the committed classic bundle at
`../../jvm/resources/marcel-ui/runtime.js`, and with it `class-groups.json` beside
the bundle and `../../test/resources/class-merge-samples.json`. The server merges
classes with `../../views/ClassMerge.scala`, which reads those groups;
`ClassMergeSpec` compares it with what the bundle answers for the samples. Installed `node_modules` are excluded
from framework identity. Application builds need no
npm installation. CI runs `npm run check` against the pinned source.

The bundle exposes `MarcelTailwindMerge` because Scala.js apps link without
modules and browser CSP excludes eval. The framework JVM jar carries the asset;
publication and local source-index serving load it before app scripts. Its URL
includes a content revision so upgrades and rollbacks use distinct cache keys.
Node hosts preload the same bundle: sbt configures framework tests, and app tests
use the [tests skill](../../.skeleton/.agents/skills/tests/SKILL.md#how-to-run).
