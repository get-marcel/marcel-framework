// App bootstrap. Kept in an external file (not an inline <script> in index.html) because the
// framework serves every page with Content-Security-Policy script-src 'self' — inline scripts
// do not execute. Add any extra startup JS here, never inline in index.html.
MarcelApp.launch(document.getElementById("root"));
