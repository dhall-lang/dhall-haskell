/** @externs */

/* Globals from dhall-lang nixops/index.html that dhall-try's JS FFI calls.
   ADVANCED_OPTIMIZATIONS preserves these names only when the externs declare
   both the globals and the properties the FFI reads or writes. */

/**
 * @constructor
 */
function DhallTryCodeMirror() {}

/** @return {string} */
DhallTryCodeMirror.prototype.getValue = function () {};

/**
 * @param {string} value
 * @return {void}
 */
DhallTryCodeMirror.prototype.setValue = function (value) {};

/**
 * @param {string} option
 * @param {*} value
 * @return {void}
 */
DhallTryCodeMirror.prototype.setOption = function (option, value) {};

/**
 * @param {string} event
 * @param {function()} handler
 * @return {void}
 */
DhallTryCodeMirror.prototype.on = function (event, handler) {};

/** @type {!DhallTryCodeMirror} */
var input;

/** @type {!DhallTryCodeMirror} */
var output;

/**
 * @constructor
 */
function DhallTryTab() {}

/** @type {?function()} */
DhallTryTab.prototype.onclick;

/** @type {!DhallTryTab} */
var dhallTab;

/** @type {!DhallTryTab} */
var typeTab;

/** @type {!DhallTryTab} */
var jsonTab;

/** @type {!DhallTryTab} */
var yamlTab;

/** @type {!DhallTryTab} */
var hashTab;

/**
 * @param {string} tabClass
 * @param {string} tabId
 * @return {void}
 */
function selectTab(tabClass, tabId) {}
