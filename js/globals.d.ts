interface JsPluginEntry {
  mime: string;
  label?: string;
  /** What the entry does: this function, or else opening `url`. */
  script?: (params: { filePath: string; fileName: string; mimeType: string }, ui: any) => void;
  /** Opened in a new tab, with {file_path}, {file_name}, {mime_type}, {download_url} and {share_url} filled in. */
  url?: string;
}

interface JsPluginNodePortDef {
  name: string;
  accepts?: string[];
  /** For JSON: the types this input expects, e.g. ['runner.input'] (none: any JSON). */
  types?: string[];
}

interface JsPluginNodeDef {
  inputs?: JsPluginNodePortDef[];
  /** For JSON, `type` names which JSON it emits, e.g. 'runner.input'. */
  output?: { produces?: string; type?: string };
  run(inputs: any, output: any, ui: any): void;
}

interface JsPluginDef {
  name: string;
  /** What it is, shown in Settings → Plugins. */
  description?: string;
  contextMenu?: JsPluginEntry[];
  viewer?: JsPluginEntry[];
  toolbar?: JsPluginEntry[];
  node?: JsPluginNodeDef;
  /** A desktop tool: an icon on the Home desktop. Clicking it calls run, or for a node plugin, opens the node. */
  desktop?: JsPluginDesktopDef;
  /** Kinds of things it can open when something asks (`ui.open(kind, subject)`): see pluginUI.ts. */
  opens?: JsPluginOpener[];
  /** The file that registered it (set by the page's loader). */
  _file?: string;
}

interface JsPluginOpener {
  /** What it opens, e.g. "plugin-script" (a plugin's code, to edit). */
  kind: string;
  /** How it's named where people choose between openers. */
  label?: string;
  run(subject: any, ui: any): void;
}

interface JsPluginDesktopDef {
  label?: string;
  icon?: string;   // boxicons class, e.g. "bx-wrench"
  /** `at`: where in the tool to open, when whoever asked said (e.g. a tab's name). */
  run?(ui: any, at?: unknown): void;
}

interface Window {
  noodleos?: {
    _jsPlugins: JsPluginDef[];
    registerPlugin(def: JsPluginDef): void;
    /** Run a plugin file's code; what it registers is that file's (set by the page's loader). */
    _loadPlugin(file: string, source: string): void;
    _currentPluginFile: string | null;
    /** The code of each plugin file as last run, by file. */
    _sources: Record<string, string>;
    /** Load problems the page caught before the app started (see pluginLog.ts). */
    _pluginErrors?: { phase: 'load' | 'register' | 'run'; file?: string; plugin?: string; message: string; stack?: string }[];
    _reportPlugin?(e: { phase: 'load' | 'register' | 'run'; file?: string; plugin?: string; message: string; stack?: string }): void;
  };
}
