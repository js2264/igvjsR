```r
library(igvjsR)

genome <- IgvGenome(genome = "sacCer3")
genome <- IgvGenome(genome = "~/genomes/S288c_Mpneumo/S288c_Mpneumo.fa")
tracks <- IgvTracks(
    mnase = list(
        `5min` = "/data/Meneu_etal/processed/MNase/MNase_Mpneumo_5min.130-200.CPM.bw",
        `10min` = "/data/Meneu_etal/processed/MNase/MNase_Mpneumo_10min.130-200.CPM.bw",
        `20min` = "/data/Meneu_etal/processed/MNase/MNase_Mpneumo_20min.130-200.CPM.bw",
        `40min` = "/data/Meneu_etal/processed/MNase/MNase_Mpneumo_40min.130-200.CPM.bw",
        `60min` = "/data/Meneu_etal/processed/MNase/MNase_Mpneumo_60min.130-200.CPM.bw"
    ), 
    CC = list(
        `rep1` = "/data/Meneu_etal/processed/MNase/MNase_Mpneumo_rep1.130-200.CPM.bw", 
        `rep2` = "/data/Meneu_etal/processed/MNase/MNase_Mpneumo_rep2.130-200.CPM.bw"
    ), 
    annots = list(
        `v75` = "http://ftp.ensembl.org/pub/release-75/gtf/saccharomyces_cerevisiae/Saccharomyces_cerevisiae.R64-1-1.75.gtf.gz", 
        `v109` = "http://ftp.ensembl.org/pub/release-108/gtf/saccharomyces_cerevisiae/Saccharomyces_cerevisiae.R64-1-1.108.gtf.gz"
    )
)
```


```r

## This loads forever
sess <- IgvSession(list(
    twoBitURL = "http://hgdownload.cse.ucsc.edu/goldenPath/sacCer3/bigZips/sacCer3.2bit"
), locus = "I:1000-2000")
genome(sess)
sess

## This loads forever
sess <- IgvSession(list(
    fastaURL = "http://ftp.ensembl.org/pub/release-75/fasta/saccharomyces_cerevisiae/dna/Saccharomyces_cerevisiae.R64-1-1.75.dna.toplevel.fa.gz"
), locus = "I:1000-2000")
genome(sess)
sess


## This loads forever
sess <- IgvSession(Rsamtools::FaFile("data/sacCer3.fa"), locus = "I:1000-2000")
genome(sess)

## This loads forever
sess <- IgvSession(genome = "data/sacCer3.fa", locus = "I:1000-2000")
genome(sess)





## This loads and I can see the sequence
sess <- IgvSession(rtracklayer::TwoBitFile("data/sacCer3.2bit"))
genome(sess)

## This loads and I can see the sequence
sess <- IgvSession(genome = 'sacCer3')
genome(sess)


```
