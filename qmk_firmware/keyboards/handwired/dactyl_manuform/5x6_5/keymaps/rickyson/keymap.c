#include QMK_KEYBOARD_H

enum custom_keycodes {
    M_UPDIR = SAFE_RANGE
};

/* QMK Repeat and Alternate Repeat */
uint16_t get_alt_repeat_key_keycode_user(uint16_t keycode, uint8_t mods) {
    switch (keycode) {
    case LSFT_T(KC_SPC): return KC_BSPC;
    case RSFT_T(KC_SPC): return KC_BSPC;
    case LALT_T(KC_BSPC): return KC_SPC;
    case KC_DOT: return M_UPDIR;
    }

    if ((mods & MOD_MASK_CTRL)) {  // Was Ctrl held?
        switch (keycode) {
        case KC_V: return LALT(KC_V);
        }
    }

    if ((mods & MOD_MASK_ALT)) {
        switch (keycode) {
        case KC_V: return LCTL(KC_V);
        }
    }

    return KC_TRNS;  // Defer to default definitions.
}

bool process_record_user(uint16_t keycode, keyrecord_t* record) {
    switch (keycode) {
        case M_UPDIR:
            if (record->event.pressed) {
                if (get_repeat_key_count() < -1) {
                    SEND_STRING("../"); // alt-repeated 2nd time, repeat with ../ instead
                } else {
                    SEND_STRING(/*.*/"./");
                }
            }
            break;
    }
    return true;
}

/* hold on other key press */
bool get_hold_on_other_key_press(uint16_t keycode, keyrecord_t *record) {
    switch (keycode) {
        case LSFT_T(KC_SPC):
            // Immediately select the hold action when another key is pressed.
            return true;
        default:
            // Do not select the hold action when another key is pressed.
            return false;
    }
}
