<div align="center">

# ShinyGO

### Paste a gene list. Get biological meaning.

A graphical web tool for gene-set enrichment analysis across many species, with publication-ready plots and no coding required.

[![Launch App](https://img.shields.io/badge/Launch-ShinyGO-2ea44f?style=for-the-badge)](http://bioinformatics.sdstate.edu/go)
[![Paper](https://img.shields.io/badge/Paper-Bioinformatics%202020-blue?style=for-the-badge)](https://doi.org/10.1093/bioinformatics/btz931)
[![Built with Shiny](https://img.shields.io/badge/Built%20with-R%20Shiny-1f77b4?style=for-the-badge)](https://shiny.posit.co/)

[**Use it online**](http://bioinformatics.sdstate.edu/go) · [**Read the paper**](https://doi.org/10.1093/bioinformatics/btz931) · [**Customized ShinyGO**](http://bioinformatics.sdstate.edu/goc/) · [**Contact us**](mailto:gelabinfo@gmail.com?Subject=ShinyGO)

<img src="www/enrich.png" alt="ShinyGO enrichment results table" width="660">

</div>

---

## Why ShinyGO?

You have a list of genes from an RNA-seq, proteomics, or screening experiment. Now you need to know what they *do*. ShinyGO answers that in seconds:

- **Fast.** Paste your genes, click Submit, and read the results. No installation, account, or scripting.
- **Broad.** Works with most common gene ID types and suggests the best-matching species automatically. Genomes come from Ensembl and STRING-db, covering animals, plants, fungi, and bacteria.
- **Visual.** Results come as tables, charts, trees, interactive networks, pathway diagrams, and genome plots that are ready for figures and talks.
- **Statistically careful.** Uses FDR-corrected hypergeometric tests and reports Fold Enrichment alongside significance, so you can tell effect size from statistical power.
- **Open source.** Runs in your browser, and the code is right here.

## What you can do with it

| | Tab | What you get |
|---|---|---|
| 📊 | **Enrichment** | Enriched GO terms and pathways with FDR, Fold Enrichment, and the genes behind each hit. Sort and filter, and download the top pathways or all of them. |
| 📈 | **Chart** | Customizable enrichment charts (choose the sort order, x-axis, and color). |
| 🌳 | **Tree** | A hierarchical clustering tree that groups significant pathways sharing many genes. |
| 🕸️ | **Network** | An interactive network of enriched pathways. Connected pathways share genes. Drag, zoom, and export. |
| 🧬 | **KEGG** | KEGG pathway diagrams with your genes highlighted in red (for supported species). |
| 🔬 | **Genes** | Your converted gene IDs with annotations, available for download. |
| 🧩 | **Groups** | Your genes grouped by high-level GO functional categories. |
| 📉 | **Plots** | Gene characteristics (compared with the rest of the genome) tested with chi-squared and t-tests. |
| 🗺️ | **Genome** | Where your genes sit along the chromosomes, with sliding-window tests for enriched regions. |
| 🤝 | **STRING** | STRING-db enrichment and protein-protein interaction networks for your gene list. |

## Gallery

<table>
  <tr>
    <td align="center"><img src="www/enrichmentChart.png" alt="Enrichment chart" width="400"><br><sub><b>Enrichment chart</b></sub></td>
    <td align="center"><img src="www/KEGG2.png" alt="KEGG pathway diagram" width="400"><br><sub><b>KEGG pathway with your genes highlighted</b></sub></td>
  </tr>
  <tr>
    <td align="center"><img src="www/GOtree3.png" alt="Hierarchical clustering tree" width="400"><br><sub><b>Hierarchical clustering of pathways</b></sub></td>
    <td align="center"><img src="www/GOnetwork2.png" alt="Enrichment network" width="400"><br><sub><b>Network of overlapping pathways</b></sub></td>
  </tr>
  <tr>
    <td align="center"><img src="www/PPInetwork2.png" alt="Protein-protein interaction network" width="400"><br><sub><b>Protein-protein interaction network</b></sub></td>
    <td align="center"><img src="www/chr.png" alt="Genes on chromosomes" width="400"><br><sub><b>Genes along the chromosomes</b></sub></td>
  </tr>
</table>

## Quick start

1. Open **[ShinyGO](http://bioinformatics.sdstate.edu/go)**.
2. Paste your gene list. Most gene ID types are accepted.
3. Check the species that was guessed for you, and change it if needed.
4. Click **Submit**, then explore the tabs above.

**Tip:** For the most reliable results, upload your own background gene list, for example all genes that passed the expression filter in your RNA-seq experiment. Without one, ShinyGO uses all protein-coding genes.

## How it works

- Query genes are mapped to Ensembl gene IDs or STRING-db protein IDs, which supply most of the ID-mapping and pathway data. For the 20 most studied species, additional pathways were collected from public databases.
- **FDR** is calculated from the nominal P-value of a hypergeometric test.
- **Fold Enrichment** is the percentage of your genes in a pathway divided by the percentage of background genes in it. It measures effect size, which is often overlooked.
- You can set an FDR cutoff and pathway size limits, remove redundant pathways, and sort by FDR, Fold Enrichment, or both.

## Citation

If ShinyGO helps your research, please cite the paper (a URL alone is not enough):

> Ge SX, Jung D, Yao R. **ShinyGO: a graphical gene-set enrichment tool for animals and plants.** *Bioinformatics* 36(8):2628–2629, 2020. [doi:10.1093/bioinformatics/btz931](https://doi.org/10.1093/bioinformatics/btz931)

## Related tools

- **[Customized ShinyGO](http://bioinformatics.sdstate.edu/goc/)** includes extra genomes requested by users. [Request a new genome here.](https://forms.gle/zLtLnqxkW187AgT76)
- **[iDEP](https://bioinformatics.sdstate.edu/idep/)** is for RNA-seq data analysis and shares many functions and databases with ShinyGO. ShinyGO was previously hosted in the [iDEP repository](https://github.com/iDEP-SDSU/idep).
- **Mirror server:** if the main server is busy, try [ge-lab.org/go](http://149.165.154.220/go/), hosted by NSF-funded JetStream2.

## Good practice

As with any enrichment tool, please double-check important results with other tools such as g:Profiler, Enrichr, STRING-db, or DAVID.

## Contact

Questions, suggestions, or data contributions? Email [gelabinfo@gmail.com](mailto:gelabinfo@gmail.com?Subject=ShinyGO) or follow [Dr. Ge on Twitter](https://twitter.com/StevenXGe) for updates.

The app is hosted at [South Dakota State University](http://bioinformatics.sdstate.edu/go).
