"""Mirror the Pulsar TidalCycles console into a terminal.

The editor's console view is small and scrolls; this prints the same stream
into a full terminal window alongside the session, which is where generation
traces (`gen'` / `gen''` scoreboards) are actually readable.

The sending half is a local patch to the tidalcycles Pulsar package -- see
scripts/pulsar-apply-patches, which must be re-run after every plugin upgrade
because `ppm install` replaces the package directory wholesale.

Bound to 127.0.0.1: the patch posts to http://localhost:5000, so there is no
reason to expose the console on any other interface. This machine is taken to
venues.

Run:  python3 scripts/tidal-monitor/listener.py
      (live/system/bin/livecode starts it automatically)
"""
from flask import Flask, request
import logging

app = Flask(__name__)

# Suppress werkzeug's per-request INFO lines; only the Tidal output should show.
log = logging.getLogger('werkzeug')
log.setLevel(logging.ERROR)


@app.route('/tidalcycles', methods=['POST'])
def tidalcycles_output():
    data = request.json
    if data and 'output' in data:
        # A panel (`info`) repaints the window from its own clear-screen code and
        # ends on its last line, so a short window keeps all four.
        print(data['output'], end='' if data.get('panel') else '\n', flush=True)
    return '', 200


if __name__ == '__main__':
    # The window only ever receives output: hide the terminal cursor.
    print('\033[?25l', end='', flush=True)
    app.run(host='127.0.0.1', port=5000)
