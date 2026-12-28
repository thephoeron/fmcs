# FMCS User Manual

The Flavors Meta-Class System (FMCS) for _Demonic Metaprogramming_ in Common
Lisp, an alternative to CLOS+MOP. It has been restored from the
[CMU AI Repository][CMUAIREPO], alongside Jürgen Walther's
[BABYLON][BABYLON] AI Workbench system, from which its sources were
extracted as a library of their own.

| Page | Covers |
|---|---|
| [Overview](overview.md) | What FMCS is, a first look, its parts, its history and its known gaps |
| [Basic Usage](basic-usage.md) | Installing, and defining flavors, demon methods, mixins, whoppers, behaviors, frames, traces and metaclasses |
| [Concepts](concepts.md) | The ideas: flavors, precedence, metaclasses, and how methods combine |
| [What Is Demonic Metaprogramming?](demonic-metaprogramming.md) | Angelic and demonic choice, and what they say about mixins, introspection and macros |
| [FMCS vs. CLOS+MOP](fmcs-vs-clos-mop.md) | What is the same, what differs, and the counterparts of each |
| [API Reference](api-reference.md) | An entry for every exported symbol and every standard message |

Conventions used on every page:

- Symbols are written without a package prefix when `fmcs` exports them, and
  with `fmcs::` when it doesn't.
- `=>` is what the form above it returns, `;; prints:` is a line that it
  prints, and `;; signals` is the type of the error that it signals. Blank
  lines and spacing in the output aren't shown.
- Each page's examples run in order in a fresh image with FMCS loaded, and
  give what they gave on SBCL 2.6.11.

## Authors

- ["the Phoeron" Colin J.E. Lupton][@thephoeron]
- Jürgen Walther

Including contributions by, and code based on the work of:

- Pierre Cointe
- Thomas Christaller
- Harry Bretthauer
- Eckehard Gross
- Jürgen Kopp

This manual's text was written by Claude (Anthropic), orchestrated by
["the Phoeron" Colin J.E. Lupton][@thephoeron], who planned its sections.

---

Copyright &copy; 1984&ndash;2026, the [FMCS Authors](https://github.com/thephoeron/fmcs#authors). Restored from the CMU AI Repository and released under the [MIT License](https://github.com/thephoeron/fmcs/blob/main/LICENSE).

> **Restoration Note:** as the documents that came with BABYLON note, Jürgen
> Walther released it, and FMCS with it, under terms similar to those of the X
> Window System, X11. The MIT License is the closest modern, standardized FOSS
> equivalent.

Back to [//thephoeron.github.io/](https://thephoeron.github.io/)

[BABYLON]: https://github.com/thephoeron/babylon
[CMUAIREPO]: https://www.cs.cmu.edu/afs/cs.cmu.edu/project/ai-repository/ai/0.html
[@thephoeron]: https://github.com/thephoeron
