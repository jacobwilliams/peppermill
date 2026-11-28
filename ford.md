---
project: peppermill
summary: A GUI viewer for SPICE kernels, in modern Fortran with PEPPER and qt-fortran.
author: Jacob Williams
project_github: https://github.com/jacobwilliams/peppermill
src_dir: ./src
         ./app
output_dir: ./doc
exclude_dir: ./build
predocmark: >
docmark: !
docmark_alt: *
predocmark_alt: |
display: public
         protected
         private
source: true
graph: false
search: true
external: pepper = https://jacobwilliams.github.io/pepper/
---

{!README.md!}
