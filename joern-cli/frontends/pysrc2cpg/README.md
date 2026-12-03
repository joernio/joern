Stage and run:
  - Build and assemble pysrc2cpg for local execution: sbt pysrc2cpg/stage
  - Run: ./pysrc2cpg.sh <path/to/sourceDirOrFile> -o <path/to/outputCpg>

Folders whose name starts with a dot (`.cache`, `.git`, ...) are never scanned. The one exception is a virtual
environment, i.e., a hidden folder with a `pyvenv.cfg`, e.g., `.venv`: it is scanned with `--ignoreVenvDir=false`
or `--venvDirs`, unless it is excluded.

Shortcomings of Python CPG representation:
  - No named parameter support
  - Incorrect instance argument for call like x.func.
    See source code comment.
  - No handling of __getattr__, __setattr__, etc.   
