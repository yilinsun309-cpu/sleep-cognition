"""Run the single analysis entry point from any working directory."""
from pathlib import Path
import nbformat
from nbclient import NotebookClient
root = Path(__file__).resolve().parents[1]
path = root / 'notebooks/analysis.ipynb'
nb = nbformat.read(path, as_version=4)
NotebookClient(nb, timeout=1200, kernel_name='python3', resources={'metadata': {'path': str(root)}}).execute()
# No machine-specific kernel paths or timing metadata in the public notebook.
nb.metadata.pop('widgets', None)
for cell in nb.cells:
    cell.metadata = {}
nbformat.write(nb, path)
print('Executed notebooks/analysis.ipynb successfully.')
