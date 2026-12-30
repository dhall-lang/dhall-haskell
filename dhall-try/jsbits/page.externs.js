/** @externs */

/* Globals from dhall-lang nixops/index.html that dhall-try's JS FFI calls.
   ADVANCED_OPTIMIZATIONS would otherwise rename those references in all.js. */

/** @type {*} */
var input;

/** @type {*} */
var output;

/** @type {*} */
var dhallTab;

/** @type {*} */
var typeTab;

/** @type {*} */
var jsonTab;

/** @type {*} */
var yamlTab;

/** @type {*} */
var hashTab;

/**
 * @param {string} tabClass
 * @param {string} tabId
 * @return {void}
 */
function selectTab(tabClass, tabId) {}
