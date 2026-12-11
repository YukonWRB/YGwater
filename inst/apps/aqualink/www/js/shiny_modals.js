(function($, shiny) {
  const messageType = "aqualink-modal";
  let pending = Promise.resolve();

  function hideCurrentModal() {
    const dialog = document.querySelector("#shiny-modal-wrapper > #shiny-modal");
    if (!dialog || !document.body.classList.contains("modal-open") ||
        !window.bootstrap.Modal.getInstance(dialog)) {
      shiny.modal.remove();
      return Promise.resolve();
    }

    return new Promise(resolve => {
      // Bootstrap restores body scrolling before emitting hidden.bs.modal.
      // Shiny also retries the hide after shown.bs.modal if it is still opening.
      $(dialog).one("hidden.bs.modal", resolve);
      shiny.modal.remove();
    });
  }

  shiny.addCustomMessageHandler(messageType, function(command) {
    pending = pending.then(async function() {
      await hideCurrentModal();
      if (command.type === "show") {
        await shiny.modal.show(command.message);
      }
    }).catch(function(error) {
      console.error("AquaLink modal update failed", error);
    });
    return pending;
  });

  $(document).on("shiny:message.aqualinkModal", function(event) {
    const message = event.message;
    const command = message?.modal;
    if (!shiny.modal?.show || !shiny.modal?.remove ||
        !window.bootstrap?.Modal?.getInstance ||
        (command?.type !== "show" && command?.type !== "remove")) {
      return;
    }

    // Route modal commands through Shiny's custom-message dispatcher so it
    // can wait for the old dialog to close before replacing its bound DOM.
    message.custom = message.custom || {};
    message.custom[messageType] = command;
    delete message.modal;
  });
})(jQuery, Shiny);
