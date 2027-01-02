"""Mirror the Pulsar TidalCycles console into a terminal.

The editor's console view is small and scrolls; this prints the same stream
into a full terminal window alongside the session, which is where generation
traces (`gen'` / `gen''` scoreboards) are actually readable.

The sending half is a local patch to the tidalcycles Pulsar package -- see
scripts/pulsar-apply-patches, which must be re-run after every plugin upgrade
because `ppm install` replaces the package directory wholesale.

Bound to 127.0.0.1: the patch posts to this machine, so there is no reason to
expose the console on any other interface. This machine is taken to venues.

The port is PORT below. It is written once more in each language that posts
here: MONITOR_PORT in scripts/pulsar-apply-patches, monitorPort in
Harmonic.Interface.Tidal.Info, MONITOR_PORT in live/system/bin/livecode. Port
5000 is not free on macOS, where the AirPlay Receiver holds it.

Run:  python3 scripts/tidal-monitor/listener.py
      (live/system/bin/livecode starts it automatically)
Try:  curl -H 'Content-Type: application/json' -d '{"output":"hi"}' 127.0.0.1:5151/tidalcycles
"""
from flask import Flask, request
import logging
import re

PORT = 5151

# The plugin's console text is HTML: rows joined by <br>, its own notes in <b>,
# muted streams in <mark>. Only those tags are undone; any other < is the
# interpreter's own text (Haskell operators, <interactive>).
PLUGIN_TAG = re.compile(r'</?(b|mark)>')


def plain(text):
    """The console text as terminal lines. Stderr arrives with its newline
    kept, and print adds one, so trailing newlines are dropped."""
    return PLUGIN_TAG.sub('', text.replace('<br>', '\n')).rstrip('\n')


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
        if data.get('panel'):
            print(data['output'], end='', flush=True)
        else:
            print(plain(data['output']), flush=True)
    return '', 200


if __name__ == '__main__':
    # The window only ever receives output: hide the terminal cursor.
    print('\033[?25l', end='', flush=True)
    # One request at a time: the patch posts each console chunk as it comes,
    # and concurrent handlers would print a long trace out of order.
    app.run(host='127.0.0.1', port=PORT, threaded=False)
