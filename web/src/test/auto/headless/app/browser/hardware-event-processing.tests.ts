import { assert } from 'chai';

import { unitTestEndPoints } from 'keyman/app/browser';
import { processForMnemonicsAndLegacy } from 'keyman/engine/main';
import { PhysicalInputEventSpec } from '@keymanapp/recorder-core';
import { DeviceSpec } from 'keyman/common/web-utils';
import { Codes, JSKeyboard, KeyEvent } from 'keyman/engine/keyboard';
import { ModifierKeyConstants } from '@keymanapp/common-types';

const ModifierCodes = Codes.modifierCodes;
const KeyCodes = Codes.keyCodes;
const preprocessKeyboardEvent = unitTestEndPoints.preprocessKeyboardEvent;

const DUMMY_DEVICE = new DeviceSpec('chrome', 'desktop', 'windows', false);

// Compare and contrast the unit tests here with those for keyboard unit testing
// in the non-positional-rules set; the output objects here should have the same format
// as the inputs for rules as used there.

describe("app/browser: hardware event processing", () => {
  describe('preprocessKeyboardEvent', () => {
    describe('positional keyboards', () => {
      it("simple shifted 'a'", () => {
        const processedEvent = preprocessKeyboardEvent(new PhysicalInputEventSpec({
          keyCode: KeyCodes.K_A,
          modifierSet: PhysicalInputEventSpec.modifierCodes.Shift,
          location: 1
        }) as any as KeyboardEvent, {
          activeKeyboard: new JSKeyboard({ KM: 0 }),
          modStateFlags: 0,
          baseLayout: 'us'
        },
          DUMMY_DEVICE
        );

        assert.isTrue(processedEvent.LisVirtualKey);
        assert.equal(processedEvent.Lcode, KeyCodes.K_A);
        assert.equal(processedEvent.Lmodifiers, ModifierCodes.SHIFT);
        assert.equal(processedEvent.Lstates, ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK);

        // Note:  Codes.modifierCodes.VIRTUAL_KEY is NOT applied here.  It's applied by the
        // compiler & filtered out directly within the `keyMatch` keyboard-API func.  It's
        // never part of the actual processed event object within KMW.
      });

      it("simple unshifted 'a'", () => {
        const processedEvent = preprocessKeyboardEvent(new PhysicalInputEventSpec({
          keyCode: KeyCodes.K_A,
          modifierSet: 0
        }) as any as KeyboardEvent, {
          activeKeyboard: new JSKeyboard({ KM: 0 }),
          modStateFlags: 0,
          baseLayout: 'us'
        },
          DUMMY_DEVICE
        );

        assert.isTrue(processedEvent.LisVirtualKey);
        assert.equal(processedEvent.Lcode, KeyCodes.K_A);
        assert.equal(processedEvent.Lmodifiers, 0);
        assert.equal(processedEvent.Lstates, ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK);
      });

      it("left-alt press", () => {
        const processedEvent = preprocessKeyboardEvent(new PhysicalInputEventSpec({
          keyCode: KeyCodes.K_ALT,
          modifierSet: PhysicalInputEventSpec.modifierCodes.Alt,
          location: 1
        }) as any as KeyboardEvent, {
          // KMBM:  Keyman Modifier BitMask
          activeKeyboard: new JSKeyboard({KM: 0}),
          modStateFlags: 0,
          baseLayout: 'us'
        },
          DUMMY_DEVICE
        );

        assert.isTrue(processedEvent.LisVirtualKey);
        assert.equal(processedEvent.Lcode, KeyCodes.K_ALT);
        assert.equal(processedEvent.Lmodifiers, ModifierCodes.ALT);
        assert.equal(processedEvent.Lstates, ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK);
      });

      it("left-alt release", () => {
        const processedEvent = preprocessKeyboardEvent(new PhysicalInputEventSpec({
          keyCode: KeyCodes.K_ALT,
          modifierSet: 0,
          location: 1
        }) as any as KeyboardEvent, {
          // KMBM:  Keyman Modifier BitMask
          activeKeyboard: new JSKeyboard({KM: 0}),
          modStateFlags: ModifierCodes.ALT,
          baseLayout: 'us'
        },
          DUMMY_DEVICE
        );

        assert.isTrue(processedEvent.LisVirtualKey);
        assert.equal(processedEvent.Lcode, KeyCodes.K_ALT);
        assert.equal(processedEvent.Lmodifiers, ModifierCodes.ALT);
        assert.equal(processedEvent.Lstates, ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK);
      });

      it('left-ctrl keydown non-chiral', () => {
        const processedEvent = preprocessKeyboardEvent(
          {
            type: 'keydown',
            keyCode: KeyCodes.K_CONTROL,
            key: 'Control',
            code: 'ControlLeft',
            altKey: false,
            ctrlKey: false,
            metaKey: false,
            shiftKey: false,
            isComposing: false,
            location: 1,
            getModifierState: (key: string) => {
              switch (key) {
                case 'NumLock':
                  return true;
                default:
                  return false;
              }
            }
          } as any as KeyboardEvent, {
          activeKeyboard: new JSKeyboard({ KM: 0 }),
          modStateFlags: ModifierKeyConstants.NOTSCROLLFLAG | ModifierKeyConstants.NUMLOCKFLAG | ModifierKeyConstants.NOTCAPITALFLAG,
          baseLayout: 'us'
        },
          DUMMY_DEVICE
        );

        assert.equal(processedEvent.Lcode, KeyCodes.K_CONTROL, 'keyCode');
        assert.equal(processedEvent.Lstates, ModifierKeyConstants.NOTSCROLLFLAG | ModifierKeyConstants.NUMLOCKFLAG | ModifierKeyConstants.NOTCAPITALFLAG, 'state');
        assert.equal(processedEvent.Lmodifiers, ModifierKeyConstants.K_CTRLFLAG, 'modifiers');
      });

      it('left-ctrl keyup non-chiral (Firefox on Linux)', () => {
        const keyboardState = {
          activeKeyboard: new JSKeyboard({ KM: 0 }),
          // Ctrl was held before this keyup
          modStateFlags: ModifierKeyConstants.NOTSCROLLFLAG | ModifierKeyConstants.NUMLOCKFLAG | ModifierKeyConstants.NOTCAPITALFLAG
            | ModifierKeyConstants.LCTRLFLAG,
          baseLayout: 'us'
        };

        const processedEvent = preprocessKeyboardEvent(
          // With Firefox on Linux the modifier flags show the state _before_ the event.
          // Other browsers on Linux and Windows show the state _after_ the event.
          {
            type: 'keyup',
            keyCode: KeyCodes.K_CONTROL,
            key: 'Control',
            code: 'ControlLeft',
            altKey: false,
            ctrlKey: true, // Firefox on Linux
            metaKey: false,
            shiftKey: false,
            isComposing: false,
            location: 1,
            getModifierState: (key: string) => {
              switch (key) {
                case 'Control': // Firefox on Linux
                case 'NumLock':
                  return true;
                default:
                  return false;
              }
            }
          } as any as KeyboardEvent,
          keyboardState,
          DUMMY_DEVICE
        );

        assert.equal(processedEvent.Lcode, KeyCodes.K_CONTROL, 'keyCode');
        assert.equal(keyboardState.modStateFlags & (ModifierKeyConstants.LCTRLFLAG | ModifierKeyConstants.RCTRLFLAG), 0, 'modStateFlags');
        assert.equal(processedEvent.Lmodifiers, 0, 'modifiers');
      });

      it('left-ctrl keyup releases ctrl (non-chiral, Chromium)', () => {
        const keyboardState = {
          activeKeyboard: new JSKeyboard({ KM: 0 }),
          // Ctrl was held before this keyup
          modStateFlags: ModifierKeyConstants.NOTSCROLLFLAG | ModifierKeyConstants.NUMLOCKFLAG | ModifierKeyConstants.NOTCAPITALFLAG
            | ModifierKeyConstants.LCTRLFLAG,
          baseLayout: 'us'
        };

        const processedEvent = preprocessKeyboardEvent(
          {
            type: 'keyup',
            keyCode: KeyCodes.K_CONTROL,
            key: 'Control',
            code: 'ControlLeft',
            altKey: false,
            ctrlKey: false,          // browser: already released on keyup, except Firefox on Linux
            metaKey: false,
            shiftKey: false,
            isComposing: false,
            location: 1,
            getModifierState: (key: string) => {
              switch (key) {
                case 'NumLock':
                  return true;
                default:
                  return false;
              }
            }
          } as any as KeyboardEvent,
          keyboardState,
          DUMMY_DEVICE
        );

        assert.equal(processedEvent.Lcode, KeyCodes.K_CONTROL, 'keyCode');
        assert.equal(keyboardState.modStateFlags & (ModifierKeyConstants.LCTRLFLAG | ModifierKeyConstants.RCTRLFLAG), 0, 'modStateFlags');
        assert.equal(processedEvent.Lmodifiers, 0, 'modifiers');
      });

      it('ctrl+shift slash keydown', () => {
        const processedEvent = preprocessKeyboardEvent(
          {
            type: 'keydown',
            keyCode: KeyCodes.K_SLASH,
            key: '?',
            code: 'Slash',
            altKey: false,
            ctrlKey: true,
            metaKey: false,
            shiftKey: true,
            isComposing: false,
            location: 0,
            getModifierState: (key: string) => {
              switch (key) {
                case 'Control':
                case 'Shift':
                case 'NumLock':
                  return true;
                default:
                  return false;
              }
            }
          } as any as KeyboardEvent, {
          activeKeyboard: new JSKeyboard({ KM: 0 }),
          modStateFlags: ModifierKeyConstants.NOTSCROLLFLAG | ModifierKeyConstants.NUMLOCKFLAG | ModifierKeyConstants.NOTCAPITALFLAG | ModifierKeyConstants.LCTRLFLAG | ModifierKeyConstants.K_SHIFTFLAG,
          baseLayout: 'us'
        },
          DUMMY_DEVICE
        );

        assert.equal(processedEvent.Lcode, KeyCodes.K_SLASH, 'keyCode');
        assert.equal(processedEvent.Lstates, ModifierKeyConstants.NOTSCROLLFLAG | ModifierKeyConstants.NUMLOCKFLAG | ModifierKeyConstants.NOTCAPITALFLAG, 'state');
        assert.equal(processedEvent.Lmodifiers, ModifierKeyConstants.K_CTRLFLAG | ModifierKeyConstants.K_SHIFTFLAG, 'modifiers');
      });

      it('AltGr E keydown on European keyboard on Linux', () => {
        const processedEvent = preprocessKeyboardEvent(
          {
            type: 'keydown',
            keyCode: KeyCodes.K_E,
            key: '€',
            code: 'KeyE',
            altKey: false,
            ctrlKey: false,
            metaKey: false,
            shiftKey: false,
            isComposing: false,
            location: 0,
            getModifierState: (key: string) => {
              switch (key) {
                case 'AltGraph':
                case 'NumLock':
                  return true;
                default:
                  return false;
              }
            }
          } as any as KeyboardEvent, {
            activeKeyboard: new JSKeyboard({ KM: 0 }),
            modStateFlags: ModifierKeyConstants.NOTSCROLLFLAG | ModifierKeyConstants.NUMLOCKFLAG | ModifierKeyConstants.NOTCAPITALFLAG | ModifierKeyConstants.RALTFLAG,
            baseLayout: 'us'
          },
          DUMMY_DEVICE
        );

        assert.equal(processedEvent.Lcode, KeyCodes.K_E, 'keyCode');
        assert.equal(processedEvent.Lstates, ModifierKeyConstants.NOTSCROLLFLAG | ModifierKeyConstants.NUMLOCKFLAG | ModifierKeyConstants.NOTCAPITALFLAG, 'state');
        assert.equal(processedEvent.Lmodifiers, ModifierKeyConstants.K_ALTFLAG, 'modifiers');
      });

      it('AltGr (LCtrl+RAlt) Q keydown on Windows', () => {
        const processedEvent = preprocessKeyboardEvent(
          {
            type: 'keydown',
            keyCode: KeyCodes.K_Q,
            key: '@',
            code: 'KeyQ',
            altKey: true,
            ctrlKey: true,
            metaKey: false,
            shiftKey: false,
            isComposing: false,
            location: 0,
            getModifierState: (key: string) => {
              switch (key) {
                case 'Control':
                case 'Alt':
                case 'AltGraph':
                case 'NumLock':
                  return true;
                default:
                  return false;
              }
            }
          } as any as KeyboardEvent, {
            activeKeyboard: new JSKeyboard({ KM: 0 }),
            modStateFlags: ModifierKeyConstants.NOTSCROLLFLAG | ModifierKeyConstants.NUMLOCKFLAG | ModifierKeyConstants.NOTCAPITALFLAG
              | ModifierKeyConstants.LCTRLFLAG | ModifierKeyConstants.RALTFLAG,
            baseLayout: 'us'
          },
          DUMMY_DEVICE
        );

        assert.equal(processedEvent.Lcode, KeyCodes.K_Q, 'keyCode');
        assert.equal(processedEvent.Lstates, ModifierKeyConstants.NOTSCROLLFLAG | ModifierKeyConstants.NUMLOCKFLAG | ModifierKeyConstants.NOTCAPITALFLAG, 'state');
        // Synthetic Ctrl flag removed, leaving Alt from AltGr
        assert.equal(processedEvent.Lmodifiers, ModifierKeyConstants.K_ALTFLAG, 'modifiers');
      });

      it('AltGr keydown (keyCode 225 on Linux) normalizes to K_ALT', () => {
        const processedEvent = preprocessKeyboardEvent(
          {
            type: 'keydown',
            keyCode: 225,
            key: 'AltGr',
            code: 'AltRight',
            altKey: false,
            ctrlKey: false,
            metaKey: false,
            shiftKey: false,
            isComposing: false,
            location: 2,
            getModifierState: (key: string) => {
              switch (key) {
                case 'Alt':
                case 'AltGraph':
                  return true;
                default:
                  return false;
              }
            }
          } as any as KeyboardEvent, {
            activeKeyboard: new JSKeyboard({KM: 0, KMBM: Codes.modifierBitmasks.CHIRAL}),
            modStateFlags: 0,
            baseLayout: 'us'
          },
          DUMMY_DEVICE
        );

        assert.equal(processedEvent.Lcode, KeyCodes.K_ALT, 'keyCode normalized to K_ALT');
        assert.equal(processedEvent.Lmodifiers, ModifierKeyConstants.RALTFLAG, 'right alt modifier preserved');
        assert.equal(processedEvent.LmodifierChange, true, 'modifier changed');
        assert.isTrue(processedEvent.isModifier, 'isModifier recognizes K_ALT');
      });

      it('AltGr keyup (keyCode 225 on Linux) resets modifier state', () => {
        const keyboardState = {
          activeKeyboard: new JSKeyboard({ KM: 0 }),
          modStateFlags: ModifierKeyConstants.RALTFLAG,
          baseLayout: 'us'
        };

        const processedEvent = preprocessKeyboardEvent(
          {
            type: 'keyup',
            keyCode: 225,
            key: 'AltGr',
            code: 'AltRight',
            altKey: false,
            ctrlKey: false,
            metaKey: false,
            shiftKey: false,
            isComposing: false,
            location: 2,
            getModifierState: (key: string) => {
              return false;
            }
          } as any as KeyboardEvent,
          keyboardState,
          DUMMY_DEVICE
        );

        assert.equal(processedEvent.Lcode, KeyCodes.K_ALT, 'keyCode normalized to K_ALT');
        assert.equal(processedEvent.LmodifierChange, true, 'modifier changed');
        assert.isTrue(processedEvent.isModifier, 'isModifier recognizes K_ALT');
        assert.equal(keyboardState.modStateFlags & ModifierKeyConstants.RALTFLAG, 0, 'RALTFLAG cleared');
      });

      it('Linux AltGr with separately held Ctrl preserves Ctrl', () => {
        // Native Linux AltGraph reports independently of Ctrl. When the user holds
        // Left Ctrl and AltGr together, Ctrl must not be stripped by the Windows
        // AltGr cleanup (which only applies to keyboards that emulate AltGr).
        const processedEvent = preprocessKeyboardEvent(
          {
            type: 'keydown',
            keyCode: KeyCodes.K_F,
            key: 'f',
            code: 'KeyF',
            altKey: false,
            ctrlKey: true,
            metaKey: false,
            shiftKey: false,
            isComposing: false,
            location: 0,
            getModifierState: (key: string) => {
              switch (key) {
                case 'Control':
                case 'AltGraph':
                case 'NumLock':
                  return true;
                default:
                  return false;
              }
            }
          } as any as KeyboardEvent, {
            // Non-chiral keyboard on Linux: native AltGraph preserves a separately held Ctrl key.
            activeKeyboard: new JSKeyboard({ KM: 0 }),
            modStateFlags: ModifierKeyConstants.NOTSCROLLFLAG | ModifierKeyConstants.NUMLOCKFLAG | ModifierKeyConstants.NOTCAPITALFLAG
              | ModifierKeyConstants.LCTRLFLAG | ModifierKeyConstants.RALTFLAG,
            baseLayout: 'us'
          },
          DUMMY_DEVICE
        );

        assert.equal(processedEvent.Lcode, KeyCodes.K_F, 'keyCode');
        // Both Ctrl and Alt preserved on Linux with native AltGraph
        assert.equal(processedEvent.Lmodifiers, ModifierKeyConstants.K_CTRLFLAG | ModifierKeyConstants.K_ALTFLAG, 'modifiers');
      });

    });

    describe('positional+chiral keyboards', () => {
      it("simple shifted 'a'", () => {
        const processedEvent = preprocessKeyboardEvent(new PhysicalInputEventSpec({
          keyCode: KeyCodes.K_A,
          modifierSet: PhysicalInputEventSpec.modifierCodes.Shift,
          location: 1
        }) as any as KeyboardEvent, {
          // KMBM:  Keyman Modifier BitMask
          activeKeyboard: new JSKeyboard({KM:0, KMBM: Codes.modifierBitmasks.CHIRAL}),
          modStateFlags: 0,
          baseLayout: 'us'
        },
          DUMMY_DEVICE
        );

        assert.isTrue(processedEvent.LisVirtualKey);
        assert.equal(processedEvent.Lcode, KeyCodes.K_A);
        assert.equal(processedEvent.Lmodifiers, ModifierCodes.SHIFT);
        assert.equal(processedEvent.Lstates, ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK);
      });

      it("simple unshifted 'a'", () => {
        const processedEvent = preprocessKeyboardEvent(new PhysicalInputEventSpec({
          keyCode: KeyCodes.K_A,
          modifierSet: 0
        }) as any as KeyboardEvent, {
          // KMBM:  Keyman Modifier BitMask
          activeKeyboard: new JSKeyboard({KM: 0, KMBM: Codes.modifierBitmasks.CHIRAL}),
          modStateFlags: 0,
          baseLayout: 'us'
        },
          DUMMY_DEVICE
        );

        assert.isTrue(processedEvent.LisVirtualKey);
        assert.equal(processedEvent.Lcode, KeyCodes.K_A);
        assert.equal(processedEvent.Lmodifiers, 0);
        assert.equal(processedEvent.Lstates, ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK);
      });

      it("left-alt press", () => {
        const processedEvent = preprocessKeyboardEvent(new PhysicalInputEventSpec({
          keyCode: KeyCodes.K_ALT,
          modifierSet: PhysicalInputEventSpec.modifierCodes.Alt,
          location: 1
        }) as any as KeyboardEvent, {
          // KMBM:  Keyman Modifier BitMask
          activeKeyboard: new JSKeyboard({KM: 0, KMBM: Codes.modifierBitmasks.CHIRAL}),
          modStateFlags: 0,
          baseLayout: 'us'
        },
          DUMMY_DEVICE
        );

        assert.isTrue(processedEvent.LisVirtualKey);
        assert.equal(processedEvent.Lcode, KeyCodes.K_ALT);
        assert.equal(processedEvent.Lmodifiers, ModifierCodes.LALT);
        assert.equal(processedEvent.Lstates, ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK);
      });

      it("left-alt release", () => {
        const processedEvent = preprocessKeyboardEvent(new PhysicalInputEventSpec({
          keyCode: KeyCodes.K_ALT,
          modifierSet: 0,
          location: 1
        }) as any as KeyboardEvent, {
          // KMBM:  Keyman Modifier BitMask
          activeKeyboard: new JSKeyboard({KM: 0, KMBM: Codes.modifierBitmasks.CHIRAL}),
          modStateFlags: ModifierCodes.LALT,
          baseLayout: 'us'
        },
          DUMMY_DEVICE
        );

        assert.isTrue(processedEvent.LisVirtualKey);
        assert.equal(processedEvent.Lcode, KeyCodes.K_ALT);
        assert.equal(processedEvent.Lmodifiers, ModifierCodes.LALT);
        assert.equal(processedEvent.Lstates, ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK);
      });

      it('right-ctrl keydown chiral', () => {
        const processedEvent = preprocessKeyboardEvent(
          {
            type: 'keydown',
            keyCode: KeyCodes.K_CONTROL,
            key: 'Control',
            code: 'ControlRight',
            altKey: false,
            ctrlKey: false,
            metaKey: false,
            shiftKey: false,
            isComposing: false,
            location: 2,
            getModifierState: (key: string) => {
              switch (key) {
                case 'NumLock':
                  return true;
                default:
                  return false;
              }
            }
          } as any as KeyboardEvent, {
            activeKeyboard: new JSKeyboard({ KM: 0, KMBM: Codes.modifierBitmasks.CHIRAL }),
            modStateFlags: ModifierKeyConstants.NOTSCROLLFLAG | ModifierKeyConstants.NUMLOCKFLAG | ModifierKeyConstants.NOTCAPITALFLAG,
            baseLayout: 'us'
          },
          DUMMY_DEVICE
        );

        assert.equal(processedEvent.Lcode, KeyCodes.K_CONTROL);
        assert.equal(processedEvent.Lstates, ModifierKeyConstants.NOTSCROLLFLAG | ModifierKeyConstants.NUMLOCKFLAG | ModifierKeyConstants.NOTCAPITALFLAG);
        assert.equal(processedEvent.Lmodifiers, ModifierKeyConstants.RCTRLFLAG);
      });

      it('left-control A keydown', () => {
        const processedEvent = preprocessKeyboardEvent(
          {
            type: 'keydown',
            keyCode: KeyCodes.K_A,
            key: 'a',
            code: 'a',
            altKey: false,
            ctrlKey: true,
            metaKey: false,
            shiftKey: false,
            isComposing: false,
            location: 0,
            getModifierState: (key: string) => {
              switch (key) {
                case 'Control':
                case 'NumLock':
                  return true;
                default:
                  return false;
              }
            }
          } as any as KeyboardEvent, {
            activeKeyboard: new JSKeyboard({ KM: 0, KMBM: Codes.modifierBitmasks.CHIRAL }),
            modStateFlags: ModifierKeyConstants.NOTSCROLLFLAG | ModifierKeyConstants.NUMLOCKFLAG | ModifierKeyConstants.NOTCAPITALFLAG | ModifierKeyConstants.LCTRLFLAG,
            baseLayout: 'us'
          },
          DUMMY_DEVICE
        );

        assert.equal(processedEvent.Lcode, KeyCodes.K_A);
        assert.equal(processedEvent.Lstates, ModifierKeyConstants.NOTSCROLLFLAG | ModifierKeyConstants.NUMLOCKFLAG | ModifierKeyConstants.NOTCAPITALFLAG);
        assert.equal(processedEvent.Lmodifiers, ModifierKeyConstants.LCTRLFLAG);
      });

    });

    describe('mnemonic keyboards', () => {
      it("simple shifted 'a'", () => {
        const processedEvent = preprocessKeyboardEvent(new PhysicalInputEventSpec({
          keyCode: KeyCodes.K_A,
          modifierSet: PhysicalInputEventSpec.modifierCodes.Shift,
          location: 1
        }) as any as KeyboardEvent, {
          activeKeyboard: new JSKeyboard({ KM: 1 }),
          modStateFlags: 0,
          baseLayout: 'us'
        },
          DUMMY_DEVICE
        );

        assert.isTrue(processedEvent.LisVirtualKey);
        assert.equal(processedEvent.Lcode, 'A'.charCodeAt(0));
        assert.equal(processedEvent.Lmodifiers, ModifierCodes.SHIFT);
        assert.equal(processedEvent.Lstates, ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK);
      });

      it("simple unshifted 'a'", () => {
        const processedEvent = preprocessKeyboardEvent(new PhysicalInputEventSpec({
          keyCode: KeyCodes.K_A,
          modifierSet: 0
        }) as any as KeyboardEvent, {
          activeKeyboard: new JSKeyboard({ KM: 1 }),
          modStateFlags: 0,
          baseLayout: 'us'
        },
          DUMMY_DEVICE
        );

        assert.isTrue(processedEvent.LisVirtualKey);
        assert.equal(processedEvent.Lcode, 'a'.charCodeAt(0));
        assert.equal(processedEvent.Lmodifiers, 0);
        assert.equal(processedEvent.Lstates, ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK);
      });
    });

    describe('legacy keyboards', () => {
      it("simple shifted 'a'", () => {
        const processedEvent = preprocessKeyboardEvent(new PhysicalInputEventSpec({
          keyCode: KeyCodes.K_A,
          modifierSet: PhysicalInputEventSpec.modifierCodes.Shift,
          location: 1
        }) as any as KeyboardEvent, {
          activeKeyboard: new JSKeyboard({ KM: undefined }),
          modStateFlags: 0,
          baseLayout: 'us'
        },
          DUMMY_DEVICE
        );

        assert.isFalse(processedEvent.LisVirtualKey);
        assert.equal(processedEvent.Lcode, 'A'.charCodeAt(0));
        assert.equal(processedEvent.Lmodifiers, 0);
        assert.equal(processedEvent.Lstates, ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK);
      });

      it("simple unshifted 'a'", () => {
        const processedEvent = preprocessKeyboardEvent(new PhysicalInputEventSpec({
          keyCode: KeyCodes.K_A,
          modifierSet: 0
        }) as any as KeyboardEvent, {
          activeKeyboard: new JSKeyboard({ KM: undefined }),
          modStateFlags: 0,
          baseLayout: 'us'
        },
          DUMMY_DEVICE
        );

        assert.isFalse(processedEvent.LisVirtualKey);
        assert.equal(processedEvent.Lcode, 'a'.charCodeAt(0));
        assert.equal(processedEvent.Lmodifiers, 0);
        assert.equal(processedEvent.Lstates, ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK);
      });

      it("'a' during left-alt", () => {
        const processedEvent = preprocessKeyboardEvent(new PhysicalInputEventSpec({
          keyCode: KeyCodes.K_A,
          modifierSet: PhysicalInputEventSpec.modifierCodes.Alt,
          location: 0
        }) as any as KeyboardEvent, {
          activeKeyboard: new JSKeyboard({ KM: undefined }),
          // Internally assumes that the ALT-press event was previously handled, with this as
          // the resulting modifier state at the time of key-press.
          modStateFlags: ModifierCodes.LALT,
          baseLayout: 'us'
        },
          DUMMY_DEVICE
        );

        // ... which is used to disable the key within the rule-processing `keyMatch` function, as
        // the keyboard's rules weren't compiled with the Codes.VIRTUAL_KEY bit set.
        assert.isTrue(processedEvent.LisVirtualKey);

        assert.equal(processedEvent.Lcode, KeyCodes.K_A);
        assert.equal(processedEvent.Lmodifiers, ModifierCodes.ALT);
        assert.equal(processedEvent.Lstates, ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK);
      });
    });
  });

  describe('processForMnemonicsAndLegacy', () => {
    describe('positional keyboards', () => {
      it("simple shifted 'a'", () => {
        const baseKeyEvent = new KeyEvent({
          Lcode: KeyCodes.K_A,
          Lmodifiers: ModifierCodes.SHIFT,
          Lstates: ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK,
          LisVirtualKey: true,
          device: DUMMY_DEVICE,
          kName: "K_A"
        });

        const finalKeyEvent = processForMnemonicsAndLegacy(
          baseKeyEvent,
          new JSKeyboard({KM: 0}),
          'us'
        );

        assert.strictEqual(finalKeyEvent, baseKeyEvent);
      });

      it("simple unshifted 'a'", () => {
        const baseKeyEvent = new KeyEvent({
          Lcode: KeyCodes.K_A,
          Lmodifiers: 0,
          Lstates: ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK,
          LisVirtualKey: true,
          device: DUMMY_DEVICE,
          kName: "K_A"
        });

        const finalKeyEvent = processForMnemonicsAndLegacy(
          baseKeyEvent,
          new JSKeyboard({KM: 0}),
          'us'
        );

        assert.strictEqual(finalKeyEvent, baseKeyEvent);
      });

      it("left-alt press", () => {
        const baseKeyEvent = new KeyEvent({
          Lcode: KeyCodes.K_ALT,
          Lmodifiers: ModifierCodes.ALT,
          Lstates: ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK,
          LisVirtualKey: true,
          device: DUMMY_DEVICE,
          kName: "K_ALT"
        });

        const finalKeyEvent = processForMnemonicsAndLegacy(
          baseKeyEvent,
          new JSKeyboard({KM: 0}),
          'us'
        );

        assert.strictEqual(finalKeyEvent, baseKeyEvent);
      });

      it("left-alt release", () => {
        const baseKeyEvent = new KeyEvent({
          Lcode: KeyCodes.K_ALT,
          Lmodifiers: 0,
          Lstates: ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK,
          LisVirtualKey: true,
          device: DUMMY_DEVICE,
          kName: "K_A"
        });

        const finalKeyEvent = processForMnemonicsAndLegacy(
          baseKeyEvent,
          new JSKeyboard({KM: 0}),
          'us'
        );

        assert.strictEqual(finalKeyEvent, baseKeyEvent);
      });
    });

    describe('positional+chiral keyboards', () => {
      it("simple shifted 'a'", () => {
        const baseKeyEvent = new KeyEvent({
          Lcode: KeyCodes.K_A,
          Lmodifiers: ModifierCodes.SHIFT,
          Lstates: ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK,
          LisVirtualKey: true,
          device: DUMMY_DEVICE,
          kName: "K_A"
        });

        const finalKeyEvent = processForMnemonicsAndLegacy(
          baseKeyEvent,
          new JSKeyboard({KM:0, KMBM: Codes.modifierBitmasks.CHIRAL}),
          'us'
        );

        assert.strictEqual(finalKeyEvent, baseKeyEvent);
      });

      it("simple unshifted 'a'", () => {
        const baseKeyEvent = new KeyEvent({
          Lcode: KeyCodes.K_A,
          Lmodifiers: 0,
          Lstates: ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK,
          LisVirtualKey: true,
          device: DUMMY_DEVICE,
          kName: "K_A"
        });

        const finalKeyEvent = processForMnemonicsAndLegacy(
          baseKeyEvent,
          new JSKeyboard({KM:0, KMBM: Codes.modifierBitmasks.CHIRAL}),
          'us'
        );

        assert.strictEqual(finalKeyEvent, baseKeyEvent);
      });

      it("left-alt press", () => {
        const baseKeyEvent = new KeyEvent({
          Lcode: KeyCodes.K_ALT,
          Lmodifiers: ModifierCodes.LALT,
          Lstates: ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK,
          LisVirtualKey: true,
          device: DUMMY_DEVICE,
          kName: "K_ALT"
        });

        const finalKeyEvent = processForMnemonicsAndLegacy(
          baseKeyEvent,
          new JSKeyboard({KM:0, KMBM: Codes.modifierBitmasks.CHIRAL}),
          'us'
        );

        assert.strictEqual(finalKeyEvent, baseKeyEvent);
      });

      it("left-alt release", () => {
        const baseKeyEvent = new KeyEvent({
          Lcode: KeyCodes.K_LALT,
          Lmodifiers: 0,
          Lstates: ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK,
          LisVirtualKey: true,
          device: DUMMY_DEVICE,
          kName: "K_A"
        });

        const finalKeyEvent = processForMnemonicsAndLegacy(
          baseKeyEvent,
          new JSKeyboard({KM:0, KMBM: Codes.modifierBitmasks.CHIRAL}),
          'us'
        );

        assert.strictEqual(finalKeyEvent, baseKeyEvent);
      });
    });

    describe('mnemonic keyboards', () => {
      it("simple shifted 'a'", () => {
        const baseKeyEvent = new KeyEvent({
          Lcode: KeyCodes.K_A,
          Lmodifiers: ModifierCodes.SHIFT,
          Lstates: ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK,
          LisVirtualKey: true,
          device: DUMMY_DEVICE,
          kName: "K_A"
        });

        const finalKeyEvent = processForMnemonicsAndLegacy(
          baseKeyEvent,
          new JSKeyboard({KM:1}),
          'us'
        );

        // May be the same instance, but the instance gets mutated.  Compare against literals
        // for expected values.
        assert.equal(finalKeyEvent.Lcode, 'A'.charCodeAt(0));
        assert.equal(finalKeyEvent.Lmodifiers, ModifierCodes.SHIFT);
        assert.isTrue(finalKeyEvent.LisVirtualKey);
      });

      it("simple unshifted 'a'", () => {
        const baseKeyEvent = new KeyEvent({
          Lcode: KeyCodes.K_A,
          Lmodifiers: 0,
          Lstates: ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK,
          LisVirtualKey: true,
          device: DUMMY_DEVICE,
          kName: "K_A"
        });

        const finalKeyEvent = processForMnemonicsAndLegacy(
          baseKeyEvent,
          new JSKeyboard({KM:1}),
          'us'
        );

        // May be the same instance, but the instance gets mutated.  Compare against literals
        // for expected values.
        assert.equal(finalKeyEvent.Lcode, 'a'.charCodeAt(0));
        assert.equal(finalKeyEvent.Lmodifiers, 0);
        assert.isTrue(finalKeyEvent.LisVirtualKey);
      });
    });

    describe('legacy keyboards', () => {

      it("simple shifted 'a'", () => {
        const baseKeyEvent = new KeyEvent({
          Lcode: KeyCodes.K_A,
          Lmodifiers: ModifierCodes.SHIFT,
          Lstates: ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK,
          LisVirtualKey: true,
          device: DUMMY_DEVICE,
          kName: "K_A"
        });

        const finalKeyEvent = processForMnemonicsAndLegacy(
          baseKeyEvent,
          new JSKeyboard({KM:undefined}),
          'us'
        );

        // The event object gets wholesale-replaced.
        assert.notStrictEqual(finalKeyEvent, baseKeyEvent);

        assert.isFalse(finalKeyEvent.LisVirtualKey);
        assert.equal(finalKeyEvent.Lcode, 'A'.charCodeAt(0));
        assert.equal(finalKeyEvent.Lmodifiers, 0);
      });

      it("simple unshifted 'a'", () => {
        const baseKeyEvent = new KeyEvent({
          Lcode: KeyCodes.K_A,
          Lmodifiers: 0,
          Lstates: ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK,
          LisVirtualKey: true,
          device: DUMMY_DEVICE,
          kName: "K_A"
        });

        const finalKeyEvent = processForMnemonicsAndLegacy(
          baseKeyEvent,
          new JSKeyboard({KM:undefined}),
          'us'
        );

        // The event object gets wholesale-replaced.
        assert.notStrictEqual(finalKeyEvent, baseKeyEvent);

        assert.isFalse(finalKeyEvent.LisVirtualKey);
        assert.equal(finalKeyEvent.Lcode, 'a'.charCodeAt(0));
        assert.equal(finalKeyEvent.Lmodifiers, 0);
      });

      it("'a' during alt", () => {
        const baseKeyEvent = new KeyEvent({
          Lcode: KeyCodes.K_A,
          Lmodifiers: ModifierCodes.ALT,
          Lstates: ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK,
          LisVirtualKey: true,
          device: DUMMY_DEVICE,
          kName: "K_A"
        });

        const finalKeyEvent = processForMnemonicsAndLegacy(
          baseKeyEvent,
          new JSKeyboard({KM:undefined}),
          'us'
        );

        // KMW 1.0 keyboards expect this to be false; setting it to true prevents the keyboard
        // from matching the event to a rule.  As KMW 1.0 keyboards shouldn't handle modifiers
        // other than shift, this acts as a filter to prevent rule processing for the unsupported
        // modifier.
        assert.isTrue(finalKeyEvent.LisVirtualKey);
        assert.equal(finalKeyEvent.Lcode, KeyCodes.K_A);
        assert.equal(finalKeyEvent.Lmodifiers, ModifierCodes.ALT);
      });

      it("'a' during left-alt (invalid state)", () => {
        // Not that such a state should ever occur, but if it did... we can ensure it's
        // handled robustly.
        const baseKeyEvent = new KeyEvent({
          Lcode: KeyCodes.K_A,
          Lmodifiers: ModifierCodes.LALT,
          Lstates: ModifierCodes.NO_CAPS | ModifierCodes.NO_NUM_LOCK | ModifierCodes.NO_SCROLL_LOCK,
          LisVirtualKey: true,
          device: DUMMY_DEVICE,
          kName: "K_A"
        });

        const finalKeyEvent = processForMnemonicsAndLegacy(
          baseKeyEvent,
          new JSKeyboard({KM:undefined}),
          'us'
        );

        // KMW 1.0 keyboards expect this to be false; setting it to true prevents the keyboard
        // from matching the event to a rule.  As KMW 1.0 keyboards shouldn't handle modifiers
        // other than shift, this acts internally as a filter to prevent rule matching for
        // events with the unsupported modifier.
        assert.isTrue(finalKeyEvent.LisVirtualKey);
        assert.equal(finalKeyEvent.Lcode, KeyCodes.K_A);
        assert.equal(finalKeyEvent.Lmodifiers, ModifierCodes.LALT);
      });
    });
  });
});
