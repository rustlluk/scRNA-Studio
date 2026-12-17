// Only real clicks in the top-level workspace can request a native action.
// No Electron or Node API is exposed to Shiny, embedded slides or external pages.
const { ipcRenderer } = require('electron');
const commands = new Map([
    ['import-load_home', 'counts'], ['import-load', 'counts'], ['integration-load', 'reference'],
    ['import-resume', 'resume'], ['resume_home', 'resume'], ['save_project', 'save'],
    ['quit_studio', 'quit'], ['start_web', 'browser']
]);
window.addEventListener('click', event => {
    if (!event.isTrusted) return;
    const target = event.target.closest('button, a');
    const command = commands.get(target?.id);
    if (!command) return;
    event.preventDefault();
    if (command !== 'browser') event.stopImmediatePropagation();
    ipcRenderer.send('studio-command', command);
}, true);
