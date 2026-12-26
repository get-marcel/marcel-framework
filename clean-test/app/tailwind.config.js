/** `.framework-sources/` is a symlink managed by App Supervision that points at the repo's
 *  `framework/` directory. Tailwind follows the symlink so utility classes used inside framework
 *  components (`bg-destructive` in the error banner, marcel.ui.* variants, ...) make it into
 *  this app's `web/app.css`. Without the framework scan, those classes appear in the rendered
 *  HTML but have no matching CSS rule — banner shows up as plain text with no background.
 *  Color mapping: shadcn CSS vars → Tailwind utilities. Components in marcel.ui.* read these exact
 *  utility names (`bg-primary`, `text-foreground`, etc.). Don't rename the keys without updating
 *  the components in framework/js/ui/.
 */
const typeRoles = ["display", "title", "section", "body", "label", "caption"];
const displayFamilyRoles = ["display", "title"];

module.exports = {
  darkMode: ['class'],
  content: [
    "./js/**/*.scala",
    "./shared/**/*.scala",
    "./.framework-sources/js/**/*.scala",
    "./.framework-sources/shared/**/*.scala",
  ],
  theme: {
    extend: {
      colors: {
        border:      "hsl(var(--border))",
        input:       "hsl(var(--input))",
        ring:        "hsl(var(--ring))",
        background:  "hsl(var(--background))",
        foreground:  "hsl(var(--foreground))",
        primary: {
          DEFAULT:     "hsl(var(--primary))",
          foreground:  "hsl(var(--primary-foreground))",
        },
        secondary: {
          DEFAULT:     "hsl(var(--secondary))",
          foreground:  "hsl(var(--secondary-foreground))",
        },
        destructive: {
          DEFAULT:     "hsl(var(--destructive))",
          foreground:  "hsl(var(--destructive-foreground))",
        },
        success: {
          DEFAULT:     "hsl(var(--success, 142.4 71.8% 27.9%) / <alpha-value>)",
          foreground:  "hsl(var(--success-foreground, 0 0% 100%) / <alpha-value>)",
        },
        warning: {
          DEFAULT:     "hsl(var(--warning, 26 90.5% 35.4%) / <alpha-value>)",
          foreground:  "hsl(var(--warning-foreground, 0 0% 100%) / <alpha-value>)",
        },
        info: {
          DEFAULT:     "hsl(var(--info, 224.3 76.3% 48%) / <alpha-value>)",
          foreground:  "hsl(var(--info-foreground, 0 0% 100%) / <alpha-value>)",
        },
        muted: {
          DEFAULT:     "hsl(var(--muted))",
          foreground:  "hsl(var(--muted-foreground))",
        },
        accent: {
          DEFAULT:     "hsl(var(--accent))",
          foreground:  "hsl(var(--accent-foreground))",
        },
        popover: {
          DEFAULT:     "hsl(var(--popover))",
          foreground:  "hsl(var(--popover-foreground))",
        },
        card: {
          DEFAULT:     "hsl(var(--card))",
          foreground:  "hsl(var(--card-foreground))",
        },
        sidebar: {
          DEFAULT:               "hsl(var(--sidebar))",
          foreground:            "hsl(var(--sidebar-foreground))",
          primary:               "hsl(var(--sidebar-primary))",
          "primary-foreground":  "hsl(var(--sidebar-primary-foreground))",
          accent:                "hsl(var(--sidebar-accent))",
          "accent-foreground":   "hsl(var(--sidebar-accent-foreground))",
          border:                "hsl(var(--sidebar-border))",
          ring:                  "hsl(var(--sidebar-ring))",
        },
      },
      borderRadius: {
        lg: "var(--radius)",
        md: "calc(var(--radius) - 2px)",
        sm: "calc(var(--radius) - 4px)",
      },
      fontFamily: {
        // App-owned values live in app.css.src; this config is framework-managed.
        // Fallbacks preserve existing apps whose app.css.src predates these tokens.
        sans:    ['var(--font-sans, "Inter", ui-sans-serif, system-ui, sans-serif)'],
        display: ['var(--font-display, "Bricolage Grotesque", "Inter", ui-sans-serif, sans-serif)'],
        mono:    ["var(--font-mono)"],
      },
      fontSize: Object.fromEntries(
        typeRoles.map((role) => [
          role,
          [
            `var(--text-${role})`,
            {
              lineHeight: `var(--text-${role}--line-height)`,
              fontWeight: `var(--text-${role}--font-weight)`,
              letterSpacing: `var(--text-${role}--letter-spacing)`,
            },
          ],
        ]),
      ),
      boxShadow: {
        soft:  "var(--shadow-soft, 0 1px 2px rgba(20,24,40,.04), 0 4px 16px rgba(20,24,40,.04))",
        lift:  "var(--shadow-lift, 0 2px 4px rgba(20,24,40,.06), 0 12px 24px rgba(20,24,40,.06))",
      },
    },
  },
  plugins: [
    ({ addComponents }) =>
      addComponents(
        Object.fromEntries(
          displayFamilyRoles.map((role) => [
            `.text-${role}`,
            { fontFamily: "var(--font-display)" },
          ]),
        ),
      ),
  ],
};
