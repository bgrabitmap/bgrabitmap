## Generation of documentation

To generate the documentation, you will need [PasDoc](https://pasdoc.github.io/) version 1.0.4 or later. Older versions, including the former fork, are not supported anymore. Download a [release](https://github.com/pasdoc/pasdoc/releases) or compile it from [its repository](https://github.com/pasdoc/pasdoc) (`make` or `fpc` on `source/console/pasdoc.dpr`).

Copy the console version of pasdoc into the [/doc](https://github.com/bgrabitmap/bgrabitmap/tree/dev-bgrabitmap/doc) folder of bgrabitmap. Then run the script called `generate.sh` (on Linux and MacOS). There is as well a batch file `generate.bat` for Windows though it doesn't generate the charts nor apply the HTML formatting.

Source positions link to the GitHub page of the commit being documented, so generate the documentation from a checkout of the released version (usually the master branch).

The charts are generated using [Graphviz](https://graphviz.org/) with its `dot` command. Some units and classes are from the `.dot` files before generating the chart in order to make it readable. They are accessible in the generated HTML documentation with the left panel.

The scripts generates the HTML documentation in a subfolder called **web**. It is not archived in this repository, considering it would take up space, is bound to be regenerated anyway and will be stored in the [documentation website](https://github.com/bgrabitmap/bgrabitmap.github.io).
