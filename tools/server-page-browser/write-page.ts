declare const ServerPageFixture: { serverHtml(): string };

// Writing here keeps page.html from holding what the writer defined.
sessionStorage.setItem("server-page", ServerPageFixture.serverHtml());
location.replace("page.html");
