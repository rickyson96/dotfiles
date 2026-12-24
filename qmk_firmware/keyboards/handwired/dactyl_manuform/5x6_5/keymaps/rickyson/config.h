/*
Copyright 2012 Jun Wako <wakojun@gmail.com>

This program is free software: you can redistribute it and/or modify
it under the terms of the GNU General Public License as published by
the Free Software Foundation, either version 2 of the License, or
(at your option) any later version.

This program is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.

You should have received a copy of the GNU General Public License
along with this program.  If not, see <http://www.gnu.org/licenses/>.
*/

#pragma once

#define EE_HANDS

#define SPLIT_USB_DETECT

#define SPLIT_USB_TIMEOUT 2500

#define TAPPING_TERM 150

// enable LSFT_T(KC_SPC) to type SPC and Shift+? subsequently
// https://docs.qmk.fm/tap_hold#quick-tap-term
#define QUICK_TAP_TERM 0

#define MK_COMBINED
#define MOUSEKEY_INTERVAL 20
#define MOUSEKEY_WHEEL_TIME_TO_MAX 30
#define MOUSEKEY_WHEEL_MAX_SPEED 12

#define HOLD_ON_OTHER_KEY_PRESS
#define HOLD_ON_OTHER_KEY_PRESS_PER_KEY
