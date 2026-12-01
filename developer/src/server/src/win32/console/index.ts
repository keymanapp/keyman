/*
 * Keyman is copyright (C) SIL Global. MIT License.
 */
import { createRequire } from 'node:module';
const require = createRequire(import.meta.url);
const {showConsole, hideConsole} = require("./node-hide-console-window");

export default { showConsole, hideConsole };
