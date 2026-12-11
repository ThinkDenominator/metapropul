/* metapropul site: a download link for the R code of each article.
   The scripts (scripts/<article>.R) are extracted from the articles by the
   pkgdown workflow, so they always match the page. */
document.addEventListener("DOMContentLoaded", function () {
  var m = window.location.pathname.match(/\/articles\/([A-Za-z0-9_-]+)\.html$/);
  if (!m || ["app", "index", "methods"].indexOf(m[1]) >= 0) return;
  var title = document.querySelector("main h1");
  if (!title) return;
  var p = document.createElement("p");
  p.className = "script-download";
  p.innerHTML = 'R code for this page: <a href="../scripts/' + m[1] + '.R" download>' + m[1] + '.R</a>';
  var header = title.closest(".page-header") || title;
  header.parentNode.insertBefore(p, header.nextSibling);
});
