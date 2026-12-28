Displaying/Visualizing Data
===========================


.. toctree::
   :maxdepth: 2

   visualization/EventTimeline
   visualization/ProcessTree
   visualization/NotebookWidgets
   visualization/FoliumMap
   visualization/TimeSeriesAnomalies
   visualization/MorphCharts
   visualization/DataViewer
   visualization/MatrixPlot
   visualization/EntityGraph
   visualization/NetworkGraph


Rendering untrusted data
------------------------

Log and entity fields can contain attacker-controlled text, including HTML.
The logon, entity, alert, row-detail, VirusTotal and map detail renderers
escape these fields before inserting them into HTML. HTML-like field values
appear as text; MSTICPy's own layout and formatting remain unchanged.

Custom display callbacks and APIs that explicitly accept HTML still require
trusted markup. When building your own HTML, escape each data value with
``html.escape(str(value), quote=True)`` before inserting it into the markup.
Do not treat notebook trust as a substitute for escaping untrusted data.
