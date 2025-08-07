// remove aria attribute from navbar
    $("#navbar").removeAttr("aria-expanded");
    $("img:not([alt])").attr("alt", "");
    // unorphan label
    $("#age > label").removeAttr("for");
    $("#age2 > label").removeAttr("for");

    // add aria labels for inputs within numeric range input
    $("#age > div > input:nth-child(1)").attr("aria-label", "Age Minimum")
    $("#age > div > input:nth-child(3)").attr("aria-label", "Age Maximum")
    $("#age2 > div > input:nth-child(1)").attr("aria-label", "Age Minimum")
    $("#age2 > div > input:nth-child(3)").attr("aria-label", "Age Maximum")

    $("#navbar-button").remove()

    // make pickerInput select/deselect all buttons tababble
    //$(".bs-select-all, .bs-deselect-all").attr("tabindex", "0")
    //$("div[aria-activedescendant]").removeAttr("aria-activedescendant")

    // uncomment below to run ADA screen reader debugger
    //andiScript=document.createElement("script");
    //andiScript.setAttribute("src","https://www.ssa.gov/accessibility/andi/andi.js");
    //document.body.appendChild(andiScript)


$("#section-deaths-by-homicide").on("shown.bs.tab", "a[data-toggle='tab']", function(e) {
    if ($(e.target)[0].innerText.includes("Firearm") && $(e.target)[0].innerText != "Firearm Information") {

    } else {
      Shiny.setInputValue("active_tab", $(e.target)[0].innerText);
    }

})

$(document).on("shiny:visualchange", function(event) {
            // make everything important tabbable
              x = $(".value-box, svg, table")
              x.attr("tabindex", "0")
             // remove titles from SVGs but put their content in aria-label for screen reader
              $("svg").each(function() {
                var title = $(this).find("title")
                if (title.length>0) {
                  $(this).removeAttr('aria-labelledby')
                  $(this).attr("aria-label", title[0].innerHTML)
                  title[0].remove()
                }
             })
})
