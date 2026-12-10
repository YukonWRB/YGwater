(() => {
  const createSelector = ".new-location-table .new-location-create input";
  const identitySelector = ".new-location-name input, .new-location-code input";
  const conflicts = new WeakMap();

  function updateConflicts(scope, ids) {
    for (const field of scope.querySelectorAll(identitySelector)) {
      const inUse = !field.disabled && (ids?.has(field.id) ?? false);
      field.closest("td").classList.toggle("new-location-conflict", inUse);
      if (inUse) {
        field.setAttribute("aria-invalid", "true");
        field.title = "Already in use in AquaCache";
      } else {
        field.removeAttribute("aria-invalid");
        field.removeAttribute("title");
      }
    }
  }

  function registerConflictHandler() {
    Shiny.addCustomMessageHandler("addDiscData.locationConflicts", (message) => {
      const container = document.getElementById(message.container);
      if (!container) return;
      const ids = new Set(message.ids);
      conflicts.set(container, ids);
      updateConflicts(container, ids);
    });
  }

  if (window.Shiny) registerConflictHandler();
  else $(registerConflictHandler);

  function updateRow(create) {
    const row = create.closest("tr");
    const skipped = !create.checked;
    row.classList.toggle("new-location-row-skipped", skipped);

    const mapping = row.querySelector(".new-location-mapping input");
    if (skipped && mapping.checked) {
      mapping.checked = false;
      mapping.dispatchEvent(new Event("change", { bubbles: true }));
    }

    for (const field of row.querySelectorAll("input, select, textarea")) {
      if (field === create) continue;
      if (field.selectize) {
        if (skipped) {
          field.selectize.disable();
        } else {
          field.selectize.enable();
        }
      } else {
        field.disabled = skipped;
      }
    }
    updateConflicts(row, conflicts.get(row.closest(".new-location-rows")));
  }

  document.addEventListener("click", (event) => {
    const button = event.target.closest(".new-location-submit");
    if (!button) return;

    // Read the visible values before Shiny sends the create button event.
    const tab = button.closest(".tab-pane");
    for (const field of tab.querySelectorAll(identitySelector)) {
      if (!field.disabled) Shiny.setInputValue(field.id, field.value);
    }
  }, true);

  $(document)
    .off(".discreteLocationRows")
    .on("change.discreteLocationRows", createSelector, function () {
      updateRow(this);
    })
    .on("shiny:bound.discreteLocationRows", createSelector, function () {
      // Let Shiny finish binding the row, including its Selectize controls.
      queueMicrotask(() => updateRow(this));
    });
})();
