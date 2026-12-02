// Opens the Import Datasets modal of the Data Import module. Used by the
// File > Import Data menu items (the "Import Dataset(s)" button is a regular
// action button bound to the same input).
window.iphraImportFile = function () {
  Shiny.setInputValue('data_import-open_import', Date.now(), { priority: 'event' });
};
