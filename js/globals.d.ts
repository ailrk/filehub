interface JsPluginEntry {
  mime: string;
  label?: string;
  script?: ((params: { filePath: string; fileName: string; mimeType: string }, ui: any) => void) | string;
  url?: string;
}

interface JsPluginNodePortDef {
  name: string;
  accepts?: string[];
}

interface JsPluginNodeDef {
  inputs?: JsPluginNodePortDef[];
  output?: { produces?: string };
  run(inputs: any, output: any, ui: any): void;
}

interface JsPluginDef {
  name: string;
  contextMenu?: JsPluginEntry[];
  viewer?: JsPluginEntry[];
  toolbar?: JsPluginEntry[];
  node?: JsPluginNodeDef;
  /** A desktop tool: an icon on the Home desktop. Clicking it calls run, or for a node plugin, opens the node. */
  desktop?: JsPluginDesktopDef;
  /** The file that registered it (set by the page's loader). */
  _file?: string;
}

interface JsPluginDesktopDef {
  label?: string;
  icon?: string;   // boxicons class, e.g. "bx-wrench"
  run?(ui: any): void;
}

interface Window {
  filehub?: {
    _jsPlugins: JsPluginDef[];
    registerPlugin(def: JsPluginDef): void;
    /** Load problems the page caught before the app started (see pluginLog.ts). */
    _pluginErrors?: { phase: 'load' | 'register' | 'run'; file?: string; plugin?: string; message: string; stack?: string }[];
    _reportPlugin?(e: { phase: 'load' | 'register' | 'run'; file?: string; plugin?: string; message: string; stack?: string }): void;
  };
}
