// The Qt desktop's colour palettes and colour picker, as data: converted from
// src/desktop/palette.py and src/desktop/color_picker_dialog.py, which the window
// cannot import.  Regenerate it, rather than editing it, when they change.

import { t } from "./i18n.ts";

/** The palettes a role can be drawn from. */
export type PaletteName = "DARK" | "LIGHT" | "COLOR_BLIND" | "OCEAN_LIGHT";

/** Each role's colour in the dark, light, colour-blind and ocean light palettes, in that order. */
export const ROLE_COLOURS: Record<string, [string, string, string, string]> = {
  BRAND_PRIMARY: ["#9b87f5", "#6248e8", "#56b4e9", "#6248e8"],
  MINDSPACE_FOLDER: ["#4B89DC", "#3b82f6", "#56b4e9", "#1f6fb2"],
  MINDSPACE_FOLDER_BREADCRUMB: ["#F0C0C8", "#2563eb", "#e69f00", "#174f80"],
  BUTTON_BACKGROUND_HOVER: ["#404040", "#e2e8f1", "#333f4d", "#d6e2ef"],
  BACKGROUND_PRIMARY: ["#080808", "#fbfcfe", "#101214", "#f6f8fb"],
  BACKGROUND_TERTIARY: ["#060606", "#ffffff", "#0d0f12", "#ffffff"],
  MESSAGE_BACKGROUND: ["#121212", "#fbfcfe", "#171b20", "#f5f9fd"],
  BACKGROUND_DIALOG: ["#1e1e1e", "#ffffff", "#1f242a", "#ffffff"],
  MENU_BACKGROUND: ["#2d2d2d", "#ffffff", "#1f242a", "#f0f0f0"],
  TAB_BAR_BACKGROUND: ["#1c1c1c", "#e6ebf3", "#11161c", "#d9e3ef"],
  MINDSPACE_TOOL_RAIL_BACKGROUND: ["#181818", "#eaeef6", "#090b0d", "#d9e6f3"],
  BACKGROUND_TERTIARY_HOVER: ["#303030", "#e8edf4", "#24303a", "#dfe8f2"],
  BACKGROUND_TERTIARY_PRESSED: ["#505050", "#d6dde8", "#344450", "#cfdbe8"],
  TEXT_SELECTED: ["#404058", "#d4e2fb", "#274b66", "#8fc4fb"],
  EDIT_BOX_BACKGROUND: ["#242454", "#ffffff", "#14181d", "#ffffff"],
  MESSAGE_USER_BACKGROUND: ["#282828", "#eef3fb", "#1a2430", "#e9f3fa"],
  MINDSPACE_BACKGROUND: ["#101010", "#f5f7fb", "#0c0f12", "#edf3f9"],
  STATUS_BAR_BACKGROUND: ["#121212", "#eef1f6", "#11161c", "#e8e8e8"],
  MESSAGE_BORDER: ["#303030", "#dde3ec", "#36424d", "#c5d3e1"],
  MENU_BORDER: ["#606060", "#cdd5e0", "#3a4856", "#b0b0b0"],
  EDIT_BOX_BORDER: ["#6060c0", "#c0cad8", "#3a4856", "#aebfd1"],
  TEXT_PRIMARY: ["#d8d8d8", "#1c2330", "#d7dde3", "#1f2933"],
  TEXT_BRIGHT: ["#ffffff", "#0b1018", "#ffffff", "#0f1720"],
  TEXT_INACTIVE: ["#909090", "#707070", "#9aa4ad", "#707070"],
  TEXT_DISABLED: ["#707070", "#9aa3b2", "#7a8590", "#65758a"],
  TEXT_HEADING: ["#ffe0a0", "#2540a0", "#56b4e9", "#204080"],
  TEXT_LINK: ["#5080ff", "#2563eb", "#56b4e9", "#185d96"],
  TEXT_RECOMMENDED: ["#ffffff", "#ffffff", "#ffffff", "#ffffff"],
  TEXT_EPHEMERAL: ["#e0a080", "#a0785c", "#d7dde3", "#a0785c"],
  BUTTON_BACKGROUND_RECOMMENDED: ["#2050c0", "#3b82f6", "#0072b2", "#1f6fb2"],
  BUTTON_BACKGROUND_RECOMMENDED_HOVER: ["#3060d0", "#2563eb", "#1689c7", "#185d96"],
  BUTTON_BACKGROUND_RECOMMENDED_PRESSED: ["#4070e0", "#1d4ed8", "#005986", "#144c7a"],
  BUTTON_BACKGROUND_DESTRUCTIVE: ["#c03020", "#e0503c", "#d55e00", "#c94a3a"],
  BUTTON_BACKGROUND_DESTRUCTIVE_HOVER: ["#d04030", "#cc4433", "#e7771a", "#b83e31"],
  TEXT_ERROR: ["#e03020", "#f04030", "#e69f00", "#f04030"],
  TEXT_SUCCESS: ["#4ade80", "#16a34a", "#009e73", "#16a34a"],
  MESSAGE_WARNING: ["#f0c040", "#7a5d00", "#f0e442", "#7a5d00"],
  MESSAGE_AI: ["#80c080", "#1d7a4d", "#009e73", "#1d7a4d"],
  TAB_BORDER_ACTIVE: ["#e03826", "#2563eb", "#56b4e9", "#1f6fff"],
  TEXT_FOUND: ["#885050", "#e0b4b4", "#7a6500", "#e0b4b4"],
  TEXT_FOUND_DIM: ["#583838", "#f4d8d8", "#433a12", "#f4d8d8"],
  VCS_MODIFIED: ["#f0c040", "#c0a020", "#f0e442", "#c0a020"],
  VCS_ADDED: ["#68b068", "#207020", "#009e73", "#207020"],
  VCS_DELETED: ["#f08080", "#c03030", "#d55e00", "#c03030"],
  VCS_RENAMED: ["#8080c0", "#4040a0", "#56b4e9", "#4040a0"],
  SWITCH_TRACK_ON: ["#5a6893", "#3b82f6", "#0072b2", "#1f6fb2"],
  TAB_BACKGROUND_ACTIVE: ["#000000", "#ffffff", "#171d24", "#ffffff"],
  SYNTAX_ERROR: ["#ff0000", "#ff0000", "#e69f00", "#ff0000"],
  SYNTAX_01: ["#80e0d0", "#007070", "#56b4e9", "#007070"],
  SYNTAX_02: ["#f0f0f0", "#202020", "#f2f2f2", "#202020"],
  SYNTAX_03: ["#68c068", "#40a040", "#8bd3c7", "#40a040"],
  SYNTAX_04: ["#ffa0eb", "#c000a0", "#cc79a7", "#c000a0"],
  SYNTAX_05: ["#808080", "#606060", "#9aa4ad", "#606060"],
  SYNTAX_06: ["#90e0e8", "#0080a0", "#56b4e9", "#0080a0"],
  SYNTAX_07: ["#e0e080", "#a0a000", "#f0e442", "#a0a000"],
  SYNTAX_08: ["#b090f0", "#5040c0", "#b596e6", "#5040c0"],
  SYNTAX_09: ["#90e0e8", "#0080a0", "#8bd3ff", "#0080a0"],
  SYNTAX_10: ["#d070d0", "#a000a0", "#cc79a7", "#a000a0"],
  SYNTAX_11: ["#80a0f0", "#0040c0", "#0072b2", "#0040c0"],
  SYNTAX_12: ["#f08080", "#c03030", "#d55e00", "#c03030"],
  SYNTAX_13: ["#ffc0eb", "#c080a0", "#b596e6", "#c080a0"],
  SYNTAX_14: ["#f0e060", "#a09040", "#e69f00", "#a09040"],
  SYNTAX_15: ["#70e0e8", "#2090a0", "#009e73", "#2090a0"],
  SYNTAX_16: ["#88d048", "#508020", "#009e73", "#508020"],
  SYNTAX_17: ["#c0c0c0", "#404040", "#d7dde3", "#404040"],
  SYNTAX_18: ["#80b080", "#609060", "#7aa6a0", "#609060"],
  SYNTAX_19: ["#c87050", "#a04020", "#e69f00", "#a04020"],
  SYNTAX_20: ["#c05040", "#b03828", "#d55e00", "#b03828"],
  SYNTAX_21: ["#30c090", "#24906c", "#009e73", "#24906c"],
  BACKGROUND_SECONDARY: ["#282828", "#eef1f6", "#1b2026", "#e8eef5"],
  BACKGROUND_GRADIENT_START: ["#080808", "#ffffff", "#101214", "#f4f4f4"],
  BACKGROUND_GRADIENT_END: ["#080808", "#eef1f6", "#101214", "#f4f4f4"],
  TAB_BACKGROUND_INACTIVE: ["#303030", "#eef1f6", "#202833", "#e7edf5"],
  MINDSPACE_HEADING: ["#242424", "#2a3b55", "#56b4e9", "#22384f"],
  BUTTON_BACKGROUND: ["#303030", "#eef1f6", "#28323d", "#e3ebf4"],
  SWITCH_TRACK_OFF: ["#303030", "#dde3ec", "#28323d", "#d7e0eb"],
  SWITCH_TRACK_BORDER: ["#505050", "#aab4c2", "#56b4e9", "#92a8bf"],
  SWITCH_KNOB: ["#d8d8d8", "#ffffff", "#ffffff", "#ffffff"],
  MESSAGE_ERROR: ["#ff6060", "#b53626", "#e69f00", "#9f3328"],
  MESSAGE_INFORMATION: ["#80b0f0", "#2563eb", "#56b4e9", "#185d96"],
};

/** The colour picker's sections: an id, a label, and the label and role of each colour. */
export const COLOUR_SECTIONS: [string, string, [string, string][]][] = [
  [
    "background",
    t("Background"),
    [
      [
        t("Primary background"),
        "BACKGROUND_PRIMARY"
      ],
      [
        t("Secondary background"),
        "BACKGROUND_SECONDARY"
      ],
      [
        t("Gradient start"),
        "BACKGROUND_GRADIENT_START"
      ],
      [
        t("Gradient end"),
        "BACKGROUND_GRADIENT_END"
      ],
      [
        t("Tertiary background"),
        "BACKGROUND_TERTIARY"
      ],
      [
        t("Tertiary hover"),
        "BACKGROUND_TERTIARY_HOVER"
      ],
      [
        t("Tertiary pressed"),
        "BACKGROUND_TERTIARY_PRESSED"
      ],
      [
        t("Dialog background"),
        "BACKGROUND_DIALOG"
      ]
    ]
  ],
  [
    "tabs",
    t("Tabs"),
    [
      [
        t("Tab bar background"),
        "TAB_BAR_BACKGROUND"
      ],
      [
        t("Active tab"),
        "TAB_BACKGROUND_ACTIVE"
      ],
      [
        t("Inactive tab"),
        "TAB_BACKGROUND_INACTIVE"
      ],
      [
        t("Active tab border"),
        "TAB_BORDER_ACTIVE"
      ]
    ]
  ],
  [
    "side_panel",
    t("Side Panel"),
    [
      [
        t("Panel background"),
        "MINDSPACE_BACKGROUND"
      ],
      [
        t("Tool rail background"),
        "MINDSPACE_TOOL_RAIL_BACKGROUND"
      ],
      [
        t("Heading text"),
        "MINDSPACE_HEADING"
      ]
    ]
  ],
  [
    "input_box",
    t("Input Box"),
    [
      [
        t("Input background"),
        "EDIT_BOX_BACKGROUND"
      ],
      [
        t("Input border"),
        "EDIT_BOX_BORDER"
      ]
    ]
  ],
  [
    "buttons",
    t("Buttons"),
    [
      [
        t("Default button"),
        "BUTTON_BACKGROUND"
      ],
      [
        t("Recommended button"),
        "BUTTON_BACKGROUND_RECOMMENDED"
      ],
      [
        t("Destructive button"),
        "BUTTON_BACKGROUND_DESTRUCTIVE"
      ]
    ]
  ],
  [
    "switches",
    t("Switches"),
    [
      [
        t("On track"),
        "SWITCH_TRACK_ON"
      ],
      [
        t("Off track"),
        "SWITCH_TRACK_OFF"
      ],
      [
        t("Track border"),
        "SWITCH_TRACK_BORDER"
      ],
      [
        t("Knob"),
        "SWITCH_KNOB"
      ]
    ]
  ],
  [
    "text",
    t("Text"),
    [
      [
        t("Primary text"),
        "TEXT_PRIMARY"
      ],
      [
        t("Bright text"),
        "TEXT_BRIGHT"
      ],
      [
        t("Disabled text"),
        "TEXT_DISABLED"
      ]
    ]
  ],
  [
    "code_highlighting",
    t("Code Highlighting"),
    [
      [
        t("Error"),
        "SYNTAX_ERROR"
      ],
      [
        t("Plain code text"),
        "SYNTAX_02"
      ],
      [
        t("Comments"),
        "SYNTAX_03"
      ],
      [
        t("Keywords"),
        "SYNTAX_13"
      ],
      [
        t("Functions"),
        "SYNTAX_07"
      ],
      [
        t("Types"),
        "SYNTAX_21"
      ],
      [
        t("Strings"),
        "SYNTAX_20"
      ],
      [
        t("Numbers and constants"),
        "SYNTAX_16"
      ],
      [
        t("Operators and punctuation"),
        "SYNTAX_17"
      ],
      [
        t("Attributes and annotations"),
        "SYNTAX_08"
      ],
      [
        t("Links and references"),
        "SYNTAX_11"
      ],
      [
        t("Headings and fences"),
        "SYNTAX_14"
      ]
    ]
  ],
  [
    "icons",
    t("Icons"),
    [
      [
        t("Folder icon"),
        "MINDSPACE_FOLDER"
      ],
      [
        t("Folder breadcrumb"),
        "MINDSPACE_FOLDER_BREADCRUMB"
      ],
      [
        t("VCS: modified"),
        "VCS_MODIFIED"
      ],
      [
        t("VCS: added"),
        "VCS_ADDED"
      ],
      [
        t("VCS: deleted"),
        "VCS_DELETED"
      ],
      [
        t("VCS: renamed"),
        "VCS_RENAMED"
      ]
    ]
  ],
  [
    "accessibility",
    t("Accessibility"),
    [
      [
        t("Error"),
        "MESSAGE_ERROR"
      ],
      [
        t("Warning"),
        "MESSAGE_WARNING"
      ],
      [
        t("Information"),
        "MESSAGE_INFORMATION"
      ],
      [
        t("Error text"),
        "TEXT_ERROR"
      ],
      [
        t("Link text"),
        "TEXT_LINK"
      ]
    ]
  ]
];

/** Whole-theme presets: a name, the two colours its button shows, and its colours as role, then mode, then colour. */
export const COLOUR_PRESETS: [string, string, string, Record<string, Record<string, string>>][] = [
  [
    t("Default"),
    "#1c1c1c",
    "#404040",
    {}
  ],
  [
    t("Enterprise Dark"),
    "#07111c",
    "#2f80c9",
    {
      "BACKGROUND_PRIMARY": {
        "DARK": "#07111c"
      },
      "BACKGROUND_SECONDARY": {
        "DARK": "#101b27"
      },
      "BACKGROUND_TERTIARY": {
        "DARK": "#0c1622"
      },
      "BACKGROUND_TERTIARY_HOVER": {
        "DARK": "#1a2b3d"
      },
      "BACKGROUND_TERTIARY_PRESSED": {
        "DARK": "#24384c"
      },
      "BACKGROUND_DIALOG": {
        "DARK": "#111d2a"
      },
      "TAB_BAR_BACKGROUND": {
        "DARK": "#09131f"
      },
      "TAB_BACKGROUND_ACTIVE": {
        "DARK": "#152536"
      },
      "TAB_BACKGROUND_INACTIVE": {
        "DARK": "#101b27"
      },
      "TAB_BORDER_ACTIVE": {
        "DARK": "#4ea1e8"
      },
      "MINDSPACE_BACKGROUND": {
        "DARK": "#08111b"
      },
      "MINDSPACE_TOOL_RAIL_BACKGROUND": {
        "DARK": "#060d14"
      },
      "MINDSPACE_HEADING": {
        "DARK": "#7ab8f0"
      },
      "MINDSPACE_FOLDER": {
        "DARK": "#4ea1e8"
      },
      "MINDSPACE_FOLDER_BREADCRUMB": {
        "DARK": "#7ab8f0"
      },
      "EDIT_BOX_BACKGROUND": {
        "DARK": "#0e1a26"
      },
      "EDIT_BOX_BORDER": {
        "DARK": "#2a4057"
      },
      "BUTTON_BACKGROUND": {
        "DARK": "#172839"
      },
      "BUTTON_BACKGROUND_HOVER": {
        "DARK": "#20354a"
      },
      "BUTTON_BACKGROUND_PRESSED": {
        "DARK": "#2a4057"
      },
      "BUTTON_BACKGROUND_RECOMMENDED": {
        "DARK": "#256ea8"
      },
      "BUTTON_BACKGROUND_RECOMMENDED_HOVER": {
        "DARK": "#2f80c9"
      },
      "BUTTON_BACKGROUND_RECOMMENDED_PRESSED": {
        "DARK": "#1d5d8f"
      },
      "BUTTON_BACKGROUND_DESTRUCTIVE": {
        "DARK": "#8b1c1c"
      },
      "SWITCH_TRACK_ON": {
        "DARK": "#256ea8"
      },
      "SWITCH_TRACK_OFF": {
        "DARK": "#172839"
      },
      "SWITCH_TRACK_BORDER": {
        "DARK": "#4ea1e8"
      },
      "SWITCH_KNOB": {
        "DARK": "#e4f8ff"
      },
      "TEXT_PRIMARY": {
        "DARK": "#d7e3ee"
      },
      "TEXT_BRIGHT": {
        "DARK": "#f3f8fc"
      },
      "TEXT_DISABLED": {
        "DARK": "#7d8fa1"
      },
      "TEXT_RECOMMENDED": {
        "DARK": "#ffffff"
      },
      "MESSAGE_BACKGROUND": {
        "DARK": "#101a25"
      },
      "MESSAGE_BACKGROUND_HOVER": {
        "DARK": "#172638"
      },
      "MESSAGE_BACKGROUND_PRESSED": {
        "DARK": "#1f3146"
      },
      "MESSAGE_USER_BACKGROUND": {
        "DARK": "#112235"
      },
      "MESSAGE_USER_BACKGROUND_HOVER": {
        "DARK": "#18304a"
      },
      "MESSAGE_USER_BACKGROUND_PRESSED": {
        "DARK": "#203d5c"
      },
      "MESSAGE_BORDER": {
        "DARK": "#2a4057"
      },
      "MESSAGE_USER_BORDER": {
        "DARK": "#356b9f"
      },
      "MESSAGE_USER": {
        "DARK": "#7ab8f0"
      },
      "MESSAGE_AI": {
        "DARK": "#64d28f"
      },
      "MESSAGE_TOOL_CALL": {
        "DARK": "#8fa8bd"
      },
      "MESSAGE_TOOL_RESULT": {
        "DARK": "#8fa8bd"
      }
    }
  ],
  [
    t("Secure Green"),
    "#05140d",
    "#25a46a",
    {
      "BACKGROUND_PRIMARY": {
        "DARK": "#05140d"
      },
      "BACKGROUND_SECONDARY": {
        "DARK": "#0b2116"
      },
      "BACKGROUND_TERTIARY": {
        "DARK": "#07180f"
      },
      "BACKGROUND_TERTIARY_HOVER": {
        "DARK": "#123021"
      },
      "BACKGROUND_TERTIARY_PRESSED": {
        "DARK": "#1a432f"
      },
      "BACKGROUND_DIALOG": {
        "DARK": "#0d2418"
      },
      "TAB_BAR_BACKGROUND": {
        "DARK": "#06140d"
      },
      "TAB_BACKGROUND_ACTIVE": {
        "DARK": "#123525"
      },
      "TAB_BACKGROUND_INACTIVE": {
        "DARK": "#0b2116"
      },
      "TAB_BORDER_ACTIVE": {
        "DARK": "#30c989"
      },
      "MINDSPACE_BACKGROUND": {
        "DARK": "#030f09"
      },
      "MINDSPACE_TOOL_RAIL_BACKGROUND": {
        "DARK": "#020b07"
      },
      "MINDSPACE_HEADING": {
        "DARK": "#5bd99d"
      },
      "MINDSPACE_FOLDER": {
        "DARK": "#30c989"
      },
      "MINDSPACE_FOLDER_BREADCRUMB": {
        "DARK": "#5bd99d"
      },
      "EDIT_BOX_BACKGROUND": {
        "DARK": "#0a1d13"
      },
      "EDIT_BOX_BORDER": {
        "DARK": "#224b36"
      },
      "BUTTON_BACKGROUND": {
        "DARK": "#123021"
      },
      "BUTTON_BACKGROUND_HOVER": {
        "DARK": "#1a432f"
      },
      "BUTTON_BACKGROUND_PRESSED": {
        "DARK": "#23583d"
      },
      "BUTTON_BACKGROUND_RECOMMENDED": {
        "DARK": "#17734a"
      },
      "BUTTON_BACKGROUND_RECOMMENDED_HOVER": {
        "DARK": "#219260"
      },
      "BUTTON_BACKGROUND_RECOMMENDED_PRESSED": {
        "DARK": "#125e3b"
      },
      "BUTTON_BACKGROUND_DESTRUCTIVE": {
        "DARK": "#8b1c1c"
      },
      "SWITCH_TRACK_ON": {
        "DARK": "#17734a"
      },
      "SWITCH_TRACK_OFF": {
        "DARK": "#123021"
      },
      "SWITCH_TRACK_BORDER": {
        "DARK": "#30c989"
      },
      "SWITCH_KNOB": {
        "DARK": "#e4ffe8"
      },
      "TEXT_PRIMARY": {
        "DARK": "#d8eadf"
      },
      "TEXT_BRIGHT": {
        "DARK": "#f1fff6"
      },
      "TEXT_DISABLED": {
        "DARK": "#7ca38d"
      },
      "TEXT_RECOMMENDED": {
        "DARK": "#ffffff"
      },
      "MESSAGE_BACKGROUND": {
        "DARK": "#0b1d13"
      },
      "MESSAGE_BACKGROUND_HOVER": {
        "DARK": "#112c1d"
      },
      "MESSAGE_BACKGROUND_PRESSED": {
        "DARK": "#173b28"
      },
      "MESSAGE_USER_BACKGROUND": {
        "DARK": "#0d2619"
      },
      "MESSAGE_USER_BACKGROUND_HOVER": {
        "DARK": "#123623"
      },
      "MESSAGE_USER_BACKGROUND_PRESSED": {
        "DARK": "#194832"
      },
      "MESSAGE_BORDER": {
        "DARK": "#224b36"
      },
      "MESSAGE_USER_BORDER": {
        "DARK": "#2a7a54"
      },
      "MESSAGE_USER": {
        "DARK": "#5bd99d"
      },
      "MESSAGE_AI": {
        "DARK": "#30c989"
      },
      "MESSAGE_TOOL_CALL": {
        "DARK": "#8fb5a0"
      },
      "MESSAGE_TOOL_RESULT": {
        "DARK": "#8fb5a0"
      }
    }
  ],
  [
    t("Midnight Blue"),
    "#061428",
    "#4b8fe8",
    {
      "BACKGROUND_PRIMARY": {
        "DARK": "#061428"
      },
      "BACKGROUND_SECONDARY": {
        "DARK": "#0c1f3a"
      },
      "BACKGROUND_TERTIARY": {
        "DARK": "#08172b"
      },
      "BACKGROUND_TERTIARY_HOVER": {
        "DARK": "#142d50"
      },
      "BACKGROUND_TERTIARY_PRESSED": {
        "DARK": "#1d3f68"
      },
      "BACKGROUND_DIALOG": {
        "DARK": "#102642"
      },
      "TAB_BAR_BACKGROUND": {
        "DARK": "#04101f"
      },
      "TAB_BACKGROUND_ACTIVE": {
        "DARK": "#113765"
      },
      "TAB_BACKGROUND_INACTIVE": {
        "DARK": "#0c1f3a"
      },
      "TAB_BORDER_ACTIVE": {
        "DARK": "#4b8fe8"
      },
      "MINDSPACE_BACKGROUND": {
        "DARK": "#030b16"
      },
      "MINDSPACE_TOOL_RAIL_BACKGROUND": {
        "DARK": "#020810"
      },
      "MINDSPACE_HEADING": {
        "DARK": "#6aa6f8"
      },
      "MINDSPACE_FOLDER": {
        "DARK": "#58a6ff"
      },
      "MINDSPACE_FOLDER_BREADCRUMB": {
        "DARK": "#8bbfff"
      },
      "EDIT_BOX_BACKGROUND": {
        "DARK": "#0c1f3a"
      },
      "EDIT_BOX_BORDER": {
        "DARK": "#113765"
      },
      "BUTTON_BACKGROUND": {
        "DARK": "#102b4a"
      },
      "BUTTON_BACKGROUND_HOVER": {
        "DARK": "#173a62"
      },
      "BUTTON_BACKGROUND_PRESSED": {
        "DARK": "#204c7e"
      },
      "BUTTON_BACKGROUND_RECOMMENDED": {
        "DARK": "#1b5790"
      },
      "BUTTON_BACKGROUND_RECOMMENDED_HOVER": {
        "DARK": "#2b6db8"
      },
      "BUTTON_BACKGROUND_RECOMMENDED_PRESSED": {
        "DARK": "#164a7a"
      },
      "BUTTON_BACKGROUND_DESTRUCTIVE": {
        "DARK": "#8b1c1c"
      },
      "SWITCH_TRACK_ON": {
        "DARK": "#2b6db8"
      },
      "SWITCH_TRACK_OFF": {
        "DARK": "#102b4a"
      },
      "SWITCH_TRACK_BORDER": {
        "DARK": "#6aa6f8"
      },
      "SWITCH_KNOB": {
        "DARK": "#eef6ff"
      },
      "TEXT_PRIMARY": {
        "DARK": "#c4dcf8"
      },
      "TEXT_BRIGHT": {
        "DARK": "#eef6ff"
      },
      "TEXT_DISABLED": {
        "DARK": "#45627f"
      },
      "TEXT_RECOMMENDED": {
        "DARK": "#ffffff"
      },
      "MESSAGE_BACKGROUND": {
        "DARK": "#0d1f36"
      },
      "MESSAGE_BACKGROUND_HOVER": {
        "DARK": "#142d4c"
      },
      "MESSAGE_BACKGROUND_PRESSED": {
        "DARK": "#1c3c64"
      },
      "MESSAGE_USER_BACKGROUND": {
        "DARK": "#0f2744"
      },
      "MESSAGE_USER_BACKGROUND_HOVER": {
        "DARK": "#16375d"
      },
      "MESSAGE_USER_BACKGROUND_PRESSED": {
        "DARK": "#1e4776"
      },
      "MESSAGE_BORDER": {
        "DARK": "#244d78"
      },
      "MESSAGE_USER_BORDER": {
        "DARK": "#2b6db8"
      },
      "MESSAGE_USER": {
        "DARK": "#8bbfff"
      },
      "MESSAGE_AI": {
        "DARK": "#64d28f"
      },
      "MESSAGE_TOOL_CALL": {
        "DARK": "#91a9c6"
      },
      "MESSAGE_TOOL_RESULT": {
        "DARK": "#91a9c6"
      }
    }
  ],
  [
    t("Enterprise Light"),
    "#f7f9fc",
    "#4b89dc",
    {
      "BACKGROUND_PRIMARY": {
        "LIGHT": "#f6f8fb"
      },
      "BACKGROUND_SECONDARY": {
        "LIGHT": "#e8eef5"
      },
      "BACKGROUND_TERTIARY": {
        "LIGHT": "#ffffff"
      },
      "BACKGROUND_TERTIARY_HOVER": {
        "LIGHT": "#dfe8f2"
      },
      "BACKGROUND_TERTIARY_PRESSED": {
        "LIGHT": "#cfdbe8"
      },
      "BACKGROUND_DIALOG": {
        "LIGHT": "#ffffff"
      },
      "TAB_BAR_BACKGROUND": {
        "LIGHT": "#d9e3ef"
      },
      "TAB_BACKGROUND_ACTIVE": {
        "LIGHT": "#ffffff"
      },
      "TAB_BACKGROUND_INACTIVE": {
        "LIGHT": "#e7edf5"
      },
      "TAB_BACKGROUND_HOVER": {
        "LIGHT": "#edf3f9"
      },
      "TAB_BORDER_ACTIVE": {
        "LIGHT": "#1f5f99"
      },
      "MINDSPACE_BACKGROUND": {
        "LIGHT": "#edf3f9"
      },
      "MINDSPACE_TOOL_RAIL_BACKGROUND": {
        "LIGHT": "#d9e6f3"
      },
      "MINDSPACE_HEADING": {
        "LIGHT": "#22384f"
      },
      "MINDSPACE_FOLDER": {
        "LIGHT": "#1f6fb2"
      },
      "MINDSPACE_FOLDER_BREADCRUMB": {
        "LIGHT": "#174f80"
      },
      "EDIT_BOX_BACKGROUND": {
        "LIGHT": "#ffffff"
      },
      "EDIT_BOX_BORDER": {
        "LIGHT": "#aebfd1"
      },
      "BUTTON_BACKGROUND": {
        "LIGHT": "#e3ebf4"
      },
      "BUTTON_BACKGROUND_HOVER": {
        "LIGHT": "#d6e2ef"
      },
      "BUTTON_BACKGROUND_PRESSED": {
        "LIGHT": "#c6d5e5"
      },
      "BUTTON_BACKGROUND_RECOMMENDED": {
        "LIGHT": "#1f6fb2"
      },
      "BUTTON_BACKGROUND_RECOMMENDED_HOVER": {
        "LIGHT": "#185d96"
      },
      "BUTTON_BACKGROUND_RECOMMENDED_PRESSED": {
        "LIGHT": "#144c7a"
      },
      "BUTTON_BACKGROUND_DESTRUCTIVE": {
        "LIGHT": "#c94a3a"
      },
      "BUTTON_BACKGROUND_DESTRUCTIVE_HOVER": {
        "LIGHT": "#b83e31"
      },
      "BUTTON_BACKGROUND_DESTRUCTIVE_PRESSED": {
        "LIGHT": "#9f3328"
      },
      "SWITCH_TRACK_ON": {
        "LIGHT": "#1f6fb2"
      },
      "SWITCH_TRACK_OFF": {
        "LIGHT": "#d7e0eb"
      },
      "SWITCH_TRACK_BORDER": {
        "LIGHT": "#92a8bf"
      },
      "SWITCH_KNOB": {
        "LIGHT": "#ffffff"
      },
      "TEXT_PRIMARY": {
        "LIGHT": "#1f2933"
      },
      "TEXT_BRIGHT": {
        "LIGHT": "#0f1720"
      },
      "TEXT_DISABLED": {
        "LIGHT": "#65758a"
      },
      "TEXT_RECOMMENDED": {
        "LIGHT": "#ffffff"
      },
      "TEXT_LINK": {
        "LIGHT": "#185d96"
      },
      "TEXT_SELECTED": {
        "LIGHT": "#cfe4fb"
      },
      "MESSAGE_BACKGROUND": {
        "LIGHT": "#f5f9fd"
      },
      "MESSAGE_BACKGROUND_HOVER": {
        "LIGHT": "#eaf2fa"
      },
      "MESSAGE_BACKGROUND_PRESSED": {
        "LIGHT": "#deeaf6"
      },
      "MESSAGE_USER_BACKGROUND": {
        "LIGHT": "#e9f3fa"
      },
      "MESSAGE_USER_BACKGROUND_HOVER": {
        "LIGHT": "#deedf8"
      },
      "MESSAGE_USER_BACKGROUND_PRESSED": {
        "LIGHT": "#d0e4f4"
      },
      "MESSAGE_BORDER": {
        "LIGHT": "#c5d3e1"
      },
      "MESSAGE_USER_BORDER": {
        "LIGHT": "#9fbede"
      },
      "MESSAGE_ATTACHMENT_BACKGROUND": {
        "LIGHT": "#eef3f8"
      },
      "MESSAGE_USER": {
        "LIGHT": "#185d96"
      },
      "MESSAGE_AI": {
        "LIGHT": "#1d7a4d"
      },
      "MESSAGE_REASONING": {
        "LIGHT": "#7a4fa3"
      },
      "MESSAGE_TOOL_CALL": {
        "LIGHT": "#526578"
      },
      "MESSAGE_TOOL_RESULT": {
        "LIGHT": "#526578"
      },
      "MESSAGE_SYNTAX": {
        "LIGHT": "#185d96"
      },
      "MESSAGE_INFORMATION": {
        "LIGHT": "#185d96"
      },
      "MESSAGE_WARNING": {
        "LIGHT": "#7a5d00"
      },
      "MESSAGE_ERROR": {
        "LIGHT": "#9f3328"
      },
      "CODE_BORDER": {
        "LIGHT": "#c5d3e1"
      },
      "TABLE_BORDER": {
        "LIGHT": "#c5d3e1"
      },
      "SCROLLBAR_BACKGROUND": {
        "LIGHT": "#e7edf5"
      },
      "SCROLLBAR_HANDLE": {
        "LIGHT": "#9eb2c8"
      }
    }
  ],
  [
    t("High Contrast"),
    "#050505",
    "#f6d400",
    {
      "BACKGROUND_PRIMARY": {
        "DARK": "#050505"
      },
      "BACKGROUND_SECONDARY": {
        "DARK": "#101010"
      },
      "BACKGROUND_TERTIARY": {
        "DARK": "#050505"
      },
      "BACKGROUND_TERTIARY_HOVER": {
        "DARK": "#1a1a1a"
      },
      "BACKGROUND_TERTIARY_PRESSED": {
        "DARK": "#242424"
      },
      "BACKGROUND_DIALOG": {
        "DARK": "#000000"
      },
      "TAB_BAR_BACKGROUND": {
        "DARK": "#050505"
      },
      "TAB_BACKGROUND_ACTIVE": {
        "DARK": "#141414"
      },
      "TAB_BACKGROUND_INACTIVE": {
        "DARK": "#0a0a0a"
      },
      "TAB_BORDER_ACTIVE": {
        "DARK": "#f6d400"
      },
      "MINDSPACE_BACKGROUND": {
        "DARK": "#000000"
      },
      "MINDSPACE_TOOL_RAIL_BACKGROUND": {
        "DARK": "#050505"
      },
      "MINDSPACE_HEADING": {
        "DARK": "#f6d400"
      },
      "MINDSPACE_FOLDER": {
        "DARK": "#f6d400"
      },
      "MINDSPACE_FOLDER_BREADCRUMB": {
        "DARK": "#ffe866"
      },
      "EDIT_BOX_BACKGROUND": {
        "DARK": "#050505"
      },
      "EDIT_BOX_BORDER": {
        "DARK": "#f6d400"
      },
      "BUTTON_BACKGROUND": {
        "DARK": "#171717"
      },
      "BUTTON_BACKGROUND_HOVER": {
        "DARK": "#242424"
      },
      "BUTTON_BACKGROUND_PRESSED": {
        "DARK": "#303030"
      },
      "BUTTON_BACKGROUND_RECOMMENDED": {
        "DARK": "#f6d400"
      },
      "BUTTON_BACKGROUND_RECOMMENDED_HOVER": {
        "DARK": "#ffe866"
      },
      "BUTTON_BACKGROUND_RECOMMENDED_PRESSED": {
        "DARK": "#d8b900"
      },
      "BUTTON_BACKGROUND_DESTRUCTIVE": {
        "DARK": "#ff6b4a"
      },
      "BUTTON_BACKGROUND_DESTRUCTIVE_HOVER": {
        "DARK": "#ff8568"
      },
      "BUTTON_BACKGROUND_DESTRUCTIVE_PRESSED": {
        "DARK": "#d95438"
      },
      "TEXT_RECOMMENDED": {
        "DARK": "#000000"
      },
      "SWITCH_TRACK_ON": {
        "DARK": "#f6d400"
      },
      "SWITCH_TRACK_OFF": {
        "DARK": "#171717"
      },
      "SWITCH_TRACK_BORDER": {
        "DARK": "#f6d400"
      },
      "SWITCH_KNOB": {
        "DARK": "#000000"
      },
      "TEXT_PRIMARY": {
        "DARK": "#f7f7f7"
      },
      "TEXT_BRIGHT": {
        "DARK": "#ffffff"
      },
      "TEXT_DISABLED": {
        "DARK": "#888888"
      },
      "MESSAGE_BACKGROUND": {
        "DARK": "#050505"
      },
      "MESSAGE_BACKGROUND_HOVER": {
        "DARK": "#111111"
      },
      "MESSAGE_BACKGROUND_PRESSED": {
        "DARK": "#1c1c1c"
      },
      "MESSAGE_USER_BACKGROUND": {
        "DARK": "#080800"
      },
      "MESSAGE_USER_BACKGROUND_HOVER": {
        "DARK": "#141000"
      },
      "MESSAGE_USER_BACKGROUND_PRESSED": {
        "DARK": "#201a00"
      },
      "MESSAGE_BORDER": {
        "DARK": "#777777"
      },
      "MESSAGE_USER_BORDER": {
        "DARK": "#f6d400"
      },
      "MESSAGE_USER": {
        "DARK": "#ffe866"
      },
      "MESSAGE_AI": {
        "DARK": "#ffffff"
      },
      "MESSAGE_TOOL_CALL": {
        "DARK": "#d0d0d0"
      },
      "MESSAGE_TOOL_RESULT": {
        "DARK": "#d0d0d0"
      }
    }
  ]
];

/** Presets that change only the colours that signal state, for colour-blind and low-vision users. */
export const ACCESSIBILITY_PRESETS: [string, string, Record<string, Record<string, string>>][] = [
  [
    t("Deuteranopia"),
    t("Red-green colorblindness (~8% of males). Uses blue/orange contrast."),
    {
      "MESSAGE_ERROR": {
        "DARK": "#e87820"
      },
      "MESSAGE_WARNING": {
        "DARK": "#2070c0"
      },
      "MESSAGE_INFORMATION": {
        "DARK": "#8840c0"
      },
      "TEXT_ERROR": {
        "DARK": "#ff9020"
      },
      "TEXT_LINK": {
        "DARK": "#4499ff"
      },
      "VCS_MODIFIED": {
        "DARK": "#0099bb"
      },
      "VCS_ADDED": {
        "DARK": "#4488ff"
      },
      "VCS_DELETED": {
        "DARK": "#e87820"
      },
      "VCS_RENAMED": {
        "DARK": "#9966ff"
      },
      "MINDSPACE_FOLDER": {
        "DARK": "#4488ff"
      },
      "MINDSPACE_FOLDER_BREADCRUMB": {
        "DARK": "#4488ff"
      }
    }
  ],
  [
    t("Protanopia"),
    t("Red-weakness (~1% of males). Uses blue/gold contrast."),
    {
      "MESSAGE_ERROR": {
        "DARK": "#c89900"
      },
      "MESSAGE_WARNING": {
        "DARK": "#0080cc"
      },
      "MESSAGE_INFORMATION": {
        "DARK": "#7733bb"
      },
      "TEXT_ERROR": {
        "DARK": "#ddaa00"
      },
      "TEXT_LINK": {
        "DARK": "#3388ff"
      },
      "VCS_MODIFIED": {
        "DARK": "#00aacc"
      },
      "VCS_ADDED": {
        "DARK": "#3388ff"
      },
      "VCS_DELETED": {
        "DARK": "#c89900"
      },
      "VCS_RENAMED": {
        "DARK": "#8855ee"
      },
      "MINDSPACE_FOLDER": {
        "DARK": "#3388ff"
      },
      "MINDSPACE_FOLDER_BREADCRUMB": {
        "DARK": "#3388ff"
      }
    }
  ],
  [
    t("Tritanopia"),
    t("Blue-yellow colorblindness (rare). Uses red/green/magenta contrast."),
    {
      "MESSAGE_ERROR": {
        "DARK": "#dd3333"
      },
      "MESSAGE_WARNING": {
        "DARK": "#ee8800"
      },
      "MESSAGE_INFORMATION": {
        "DARK": "#22aa55"
      },
      "TEXT_ERROR": {
        "DARK": "#ff4444"
      },
      "TEXT_LINK": {
        "DARK": "#cc44cc"
      },
      "VCS_MODIFIED": {
        "DARK": "#ee8800"
      },
      "VCS_ADDED": {
        "DARK": "#22cc66"
      },
      "VCS_DELETED": {
        "DARK": "#dd3333"
      },
      "VCS_RENAMED": {
        "DARK": "#cc44cc"
      },
      "MINDSPACE_FOLDER": {
        "DARK": "#ee8800"
      },
      "MINDSPACE_FOLDER_BREADCRUMB": {
        "DARK": "#ee8800"
      }
    }
  ],
  [
    t("High Contrast"),
    t("Maximum contrast for low-vision users."),
    {
      "BACKGROUND_PRIMARY": {
        "DARK": "#000000"
      },
      "BACKGROUND_SECONDARY": {
        "DARK": "#111111"
      },
      "BACKGROUND_DIALOG": {
        "DARK": "#0a0a0a"
      },
      "TEXT_PRIMARY": {
        "DARK": "#ffffff"
      },
      "TEXT_BRIGHT": {
        "DARK": "#ffff00"
      },
      "TEXT_DISABLED": {
        "DARK": "#aaaaaa"
      },
      "TEXT_ERROR": {
        "DARK": "#ff4422"
      },
      "TEXT_LINK": {
        "DARK": "#66ccff"
      },
      "MESSAGE_ERROR": {
        "DARK": "#ff2200"
      },
      "MESSAGE_WARNING": {
        "DARK": "#ffcc00"
      },
      "MESSAGE_INFORMATION": {
        "DARK": "#00ccff"
      },
      "VCS_MODIFIED": {
        "DARK": "#ffcc00"
      },
      "VCS_ADDED": {
        "DARK": "#00ff88"
      },
      "VCS_DELETED": {
        "DARK": "#ff2200"
      },
      "VCS_RENAMED": {
        "DARK": "#00ccff"
      },
      "MINDSPACE_FOLDER": {
        "DARK": "#ffcc00"
      },
      "MINDSPACE_FOLDER_BREADCRUMB": {
        "DARK": "#ffcc00"
      },
      "TAB_BORDER_ACTIVE": {
        "DARK": "#ffffff"
      },
      "EDIT_BOX_BORDER": {
        "DARK": "#ffffff"
      }
    }
  ]
];
