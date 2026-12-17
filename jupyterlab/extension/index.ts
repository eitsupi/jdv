// A JupyterLab 4 frontend for jdv over a Jupyter comm.
//
// This single file is a JupyterLab plugin. It can be loaded as it is with the
// JupyterLab Plugin Playground (see ../README.md). It knows the jdv v1 protocol
// and the comm binding below, but nothing about the kernel's language.
//
// Comm binding, version 1: the kernel opens a comm to the "jdv.comm" target
// with `data = {"version": 1}`. Each comm message in either direction has
// `data = {"jdv": "<one jdv v1 JSON message>"}`. A response whose result has a
// `transfer` descriptor carries its body as the single buffer of the message.
// Closing the comm, from either side, ends the jdv session.

import type { JupyterFrontEnd, JupyterFrontEndPlugin } from '@jupyterlab/application';
import { MainAreaWidget } from '@jupyterlab/apputils';
import { PageConfig, URLExt } from '@jupyterlab/coreutils';
import { INotebookTracker, NotebookPanel } from '@jupyterlab/notebook';
import type { Kernel, KernelMessage } from '@jupyterlab/services';
import { Widget } from '@lumino/widgets';

const TARGET = 'jdv.comm';
const BINDING_VERSION = 1;
const PROTOCOL_VERSION = 1;
const PAGE_ROWS = 20;
const PAGE_BYTES = 262144;
const ARROW_SCRIPT = 'arrow-21.2.0.min.js';

type Json = any;

interface ViewDescriptor {
  view: string;
  generation: number;
  title: string;
  access: 'random' | 'sequential';
  columns: { name: string }[];
}

interface Viewer {
  start(): void;
  stop(reason: string, closeComm?: boolean): void;
  receive(message: Json, buffers: ArrayBuffer[] | ArrayBufferView[]): Promise<void>;
  notify(message: Json): void;
}

let arrowReady: Promise<Json> | undefined;

// Apache Arrow JS, from the Jupyter server's static files. The demo serves the
// copy vendored in server/web/vendor.
function loadArrow(): Promise<Json> {
  return (arrowReady ??= new Promise((resolve, reject) => {
    const script = document.createElement('script');
    script.src = URLExt.join(PageConfig.getBaseUrl(), 'static', ARROW_SCRIPT);
    script.onload = () => resolve((globalThis as Json).Arrow);
    script.onerror = () => {
      arrowReady = undefined;
      reject(new Error('Apache Arrow JavaScript failed to load.'));
    };
    document.head.append(script);
  }));
}

function mountViewer(
  app: JupyterFrontEnd,
  kernel: Kernel.IKernelConnection,
  comm: Kernel.IComm,
  descriptor: ViewDescriptor
): Viewer {
  const content = new Widget();
  content.addClass('jdv-viewer');
  const status = document.createElement('p');
  status.className = 'jdv-viewer-status';
  status.setAttribute('role', 'status');
  const next = document.createElement('button');
  next.className = 'jdv-viewer-next';
  next.textContent = 'Load next page';
  next.disabled = true;
  const table = document.createElement('table');
  const names = table.createTHead().insertRow();
  for (const column of descriptor.columns) {
    const name = document.createElement('th');
    name.scope = 'col';
    name.textContent = column.name;
    names.append(name);
  }
  const rows = table.createTBody();
  content.node.append(status, next, table);

  const widget = new MainAreaWidget({ content });
  widget.id = `jdv-viewer-${comm.commId}`;
  widget.title.label = descriptor.title;
  widget.title.closable = true;
  app.shell.add(widget, 'main');
  app.shell.activateById(widget.id);

  let sequence = 0;
  let pending: string | undefined;
  let decoding = false;
  let offset = 0;
  let stopped = false;

  const showWaiting = () => {
    if (!pending || stopped) return;
    status.textContent =
      kernel.status === 'busy'
        ? 'The kernel is busy. The request is answered when the running cell finishes.'
        : 'Waiting for the kernel…';
  };

  // A stopped viewer keeps no rows: they may no longer match the kernel's data.
  const stop = (reason: string, closeComm = true) => {
    if (stopped) return;
    stopped = true;
    pending = undefined;
    rows.replaceChildren();
    next.disabled = true;
    status.textContent = `${reason} Run View() again to see the data.`;
    content.addClass('jdv-viewer-stopped');
    kernel.connectionStatusChanged.disconnect(onConnectionStatus);
    kernel.statusChanged.disconnect(onKernelStatus);
    kernel.disposed.disconnect(onKernelDisposed);
    if (closeComm && !comm.isDisposed) {
      try {
        comm.close();
      } catch {
        // The kernel connection may already be gone.
      }
    }
  };
  const onConnectionStatus = (_: unknown, state: Kernel.ConnectionStatus) => {
    if (state !== 'connected') stop('The connection to the kernel was lost.');
  };
  const onKernelStatus = (_: unknown, state: Kernel.Status) => {
    if (['dead', 'restarting', 'autorestarting', 'terminating'].includes(state)) {
      stop('The kernel stopped.');
    } else {
      showWaiting();
    }
  };
  const onKernelDisposed = () => stop('The kernel connection was closed.');
  kernel.connectionStatusChanged.connect(onConnectionStatus);
  kernel.statusChanged.connect(onKernelStatus);
  kernel.disposed.connect(onKernelDisposed);
  widget.disposed.connect(() => stop('The viewer was closed.'));

  // Requests are never retried automatically: a stream/next page is consumed
  // by the kernel as soon as it is produced.
  function request() {
    if (stopped || pending || decoding) return;
    pending = `jdv-${++sequence}`;
    const params: Json = { view: descriptor.view, generation: descriptor.generation };
    let method: string;
    if (descriptor.access === 'sequential') {
      method = 'stream/next';
      Object.assign(params, { max_rows: PAGE_ROWS, max_bytes: PAGE_BYTES });
    } else {
      method = 'grid/rows';
      Object.assign(params, { offset, limit: PAGE_ROWS });
    }
    next.disabled = true;
    showWaiting();
    try {
      comm.send({ jdv: JSON.stringify({ id: pending, method, params }) });
    } catch {
      stop('The request could not be sent to the kernel.');
    }
  }
  next.onclick = request;

  function append(values: unknown[]) {
    const row = rows.insertRow();
    for (const value of values) {
      row.insertCell().textContent = value == null ? '' : String(value);
    }
  }

  return {
    start: request,
    stop,
    notify(message) {
      if (message.method === 'view/closed' && message.params?.view === descriptor.view) {
        stop('The view was closed by the kernel.');
      }
    },
    async receive(message, buffers) {
      if (stopped || pending === undefined || message.id !== pending) return;
      // Claim the response before Arrow can yield to another Comm message.
      pending = undefined;
      if (message.error) {
        if (descriptor.access === 'sequential') {
          // The page may or may not have been consumed: do not continue.
          stop(`The kernel reported an error: ${message.error.message}`);
        } else {
          status.textContent = message.error.message;
          next.disabled = false;
        }
        return;
      }
      const result = message.result;
      try {
        if (result?.view !== descriptor.view || result?.generation !== descriptor.generation) {
          throw new Error('The kernel answered for a different view.');
        }
        if (descriptor.access === 'sequential') {
          if (result.first_row !== offset) {
            throw new Error('An Arrow page was lost.');
          }
          const payload = buffers[0];
          if (
            buffers.length !== 1 ||
            result.transfer?.encoding !== 'arrow-ipc' ||
            payload.byteLength !== result.transfer.byte_length
          ) {
            throw new Error('The kernel sent an invalid Arrow IPC buffer.');
          }
          const bytes = ArrayBuffer.isView(payload)
            ? new Uint8Array(payload.buffer, payload.byteOffset, payload.byteLength)
            : new Uint8Array(payload);
          if (bytes.length > 0) {
            decoding = true;
            status.textContent = 'Decoding Arrow page…';
            const arrow = await loadArrow();
            if (stopped) return;
            for (const row of arrow.tableFromIPC(bytes)) {
              append(descriptor.columns.map(column => row[column.name]));
            }
          }
          offset = result.rows_seen;
          next.disabled = result.done;
        } else {
          const columns = result.data.columns;
          for (let i = 0; i < result.limit; i++) {
            append(columns.map((column: Json) => column.data.display?.[i] ?? column.data.values[i]));
          }
          offset += result.limit;
          next.disabled = result.limit === 0 || offset >= result.total;
        }
        status.textContent = `${offset} rows loaded.`;
      } catch (error) {
        stop((error as Error).message);
      } finally {
        decoding = false;
      }
    }
  };
}

function attachKernel(app: JupyterFrontEnd, kernel: Kernel.IKernelConnection) {
  kernel.registerCommTarget(TARGET, (comm, open) => {
    if ((open.content.data as Json)?.version !== BINDING_VERSION) {
      comm.close();
      return;
    }
    let viewer: Viewer | undefined;
    let hello = false;
    comm.onClose = () => viewer?.stop('The kernel closed the viewer.', false);
    comm.onMsg = (msg: KernelMessage.ICommMsgMsg) => {
      let message: Json;
      try {
        message = JSON.parse((msg.content.data as Json).jdv);
      } catch {
        // A viewer closes the comm when it stops.
        if (viewer) {
          viewer.stop('The kernel sent an invalid message.');
        } else {
          comm.close();
        }
        return;
      }
      const buffers = (msg.buffers ?? []) as ArrayBuffer[];
      if (message.method === 'hello') {
        hello = message.params?.protocol === PROTOCOL_VERSION;
        if (!hello) comm.close();
      } else if (message.method === 'view/open') {
        if (hello && !viewer && ['random', 'sequential'].includes(message.params?.access)) {
          viewer = mountViewer(app, kernel, comm, message.params);
          viewer.start();
        }
      } else if (Object.hasOwn(message, 'id')) {
        void viewer?.receive(message, buffers);
      } else {
        viewer?.notify(message);
      }
    };
  });
}

const plugin: JupyterFrontEndPlugin<void> = {
  id: 'jdv-jupyterlab:viewer',
  description: 'Shows jdv views opened by a kernel over a comm.',
  autoStart: true,
  requires: [INotebookTracker],
  activate(app: JupyterFrontEnd, notebooks: INotebookTracker) {
    const attached = new WeakSet<Kernel.IKernelConnection>();
    function watch(panel: NotebookPanel) {
      const session = panel.sessionContext;
      const attach = () => {
        const kernel = session.session?.kernel;
        if (!kernel || attached.has(kernel)) return;
        attached.add(kernel);
        attachKernel(app, kernel);
      };
      session.kernelChanged.connect(attach);
      panel.disposed.connect(() => session.kernelChanged.disconnect(attach));
      attach();
    }
    notebooks.forEach(watch);
    notebooks.widgetAdded.connect((_, panel) => watch(panel));
  }
};

export default plugin;
