CSVLINE.lsp
Automatically draws multiple polylines by reading Northing and Easting coordinates from a CSV file. It is designed for generating large-scale grids and site layouts instantlywithout manual data entry.
EXAMPLE CSV
SR.NO.,X,Y,A,B,P,Q,S,T
1,500.25,1200.50,510.75,1215.00,-,-,-,-
2,510.75,1215.00,525.10,1230.45,-,-,-,-

CURVESEG.lsp
Analyzes a polyline to identify and label concave, convex, and straight segments. This is used to determine inward or outward curvature paths for road and tunnel alignments.

DIVIDEPOLY.lsp
Offers two methods for segmenting lines: DVPOLY divides a polyline by a specific number of vertices, while DSPOLY divides it into equal segments based on a target length provided by the user.

EPOINT.lsp
Automatically places a point entity at every vertex of a selected polyline, making it easier to identify nodes for survey or structural checks.

NMC-Annotative.lsp
An intelligent labeling tool that places sequential numbers (1, 2, 3...) inside circles with a single click. It removes the need to manually type or copy-paste numbers for structural tags.

POTOCSV.lsp
Extracts the coordinates of selected points in the drawing and exports them directly into a CSV file with a user-defined name and location.

XYZE.lsp
Similar to POTOCSV, but specifically extracts the coordinates of every vertex along a polyline, useful for generating detailed geometric reports.