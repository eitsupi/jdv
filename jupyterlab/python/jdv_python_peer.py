"""A minimal jdv producer in Python, for the JupyterLab viewer.

It answers the same comm binding as the R adapter, with a fixed table, to show
that the frontend does not depend on R. It is a demonstration, not a package:
it implements only `hello`, `view/open` and `grid/rows`.

In a notebook on a Python kernel (ipykernel):

    exec(open("jdv_python_peer.py").read())
    view_rows("Python peer", ["label", "value"], [["alpha", 11], ["beta", 22]])
"""

import json

from comm import create_comm

TARGET = "jdv.comm"
BINDING_VERSION = 1


def view_rows(title, names, rows):
    """Open a viewer for `rows`, a list of rows of `names` columns."""
    global jdv_peer_comm
    if globals().get("jdv_peer_comm") is not None:
        jdv_peer_comm.close()
    comm = create_comm(target_name=TARGET, data={"version": BINDING_VERSION})
    jdv_peer_comm = comm

    def send(message):
        comm.send({"jdv": json.dumps(message)})

    def column(position, name):
        values = [row[position] for row in rows]
        kind = "integer" if all(isinstance(v, int) for v in values) else "string"
        return {
            "schema": {"position": position, "name": name, "type": kind,
                       "sortable": False, "filterable": False, "drillable": False,
                       "native_type": [kind]},
            "values": values,
        }

    columns = [column(i, name) for i, name in enumerate(names)]

    def rows_result(request):
        params = request.get("params", {})
        offset = max(0, int(params.get("offset", 0)))
        limit = max(0, min(int(params.get("limit", 0)), len(rows) - offset))
        return {
            "view": "v-1",
            "generation": 1,
            "total": len(rows),
            "total_unfiltered": len(rows),
            "offset": offset,
            "limit": limit,
            "data": {
                "source_row": list(range(offset, offset + limit)),
                "row_labels": None,
                "columns": [
                    {"schema": c["schema"],
                     "data": {"values": c["values"][offset:offset + limit],
                              "na_rows": []},
                     "errors": {}}
                    for c in columns
                ],
            },
        }

    @comm.on_msg
    def answer(message):
        request = json.loads(message["content"]["data"]["jdv"])
        if "id" not in request:
            return
        if request.get("method") == "grid/rows":
            send({"id": request["id"], "result": rows_result(request), "warnings": []})
        else:
            send({"id": request["id"], "error": {
                "code": "unsupported",
                "message": "This demonstration only answers grid/rows."},
                "warnings": []})

    limits = {"max_request_bytes": 1048576, "max_message_bytes": 10485760,
              "queue_messages": 1, "queue_bytes": 1048576,
              "max_unacked_frames": 1, "max_unacked_bytes": 1048576}
    send({"method": "hello", "params": {
        "protocol": 1, "session": "python-peer", "wake": False,
        "producer": {"name": "jdv-python-peer", "version": "0"},
        "limits": limits}})
    send({"method": "view/open", "params": {
        "view": "v-1", "generation": 1, "title": title, "access": "random",
        "kind": "grid", "encoding": "jdv-json",
        "columns": [{"name": name} for name in names]}})
