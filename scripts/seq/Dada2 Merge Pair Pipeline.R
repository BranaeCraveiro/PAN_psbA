library(dada2)
library(ShortRead)

path <- setwd("C:\\Users\\Owner\\OneDrive\\Documents\\GW Lab\\PAN\\sequences")
list.files(path)

#separating forward and reverse fastq filenames 
fnFs <- sort(list.files(path, pattern="_F.fastq$", full.names = TRUE))
fnRs <- sort(list.files(path, pattern="_R.fastq$", full.names = TRUE))

#need to make sure there is a forward and reverse read for each sample or else merge pairs breaks

#extracting sample ids from forward & reverse reads
#note to self: sub replaces the end of the file name with blanks so they actually can match up 
sampleF <- sub("_F.fastq$", "", basename(fnFs))
sampleR <- sub("_R.fastq$", "", basename(fnRs))

#filtering for samples that have a pair 
keepF <- sampleF %in% sampleR
keepR <- sampleR %in% sampleF

fnFs <- fnFs[keepF]
fnRs <- fnRs[keepR]

sampleF <- sampleF[keepF]
sampleR <- sampleR[keepR]

#reorder reverse list to match forward order (mergepairs only words if in order)
fnRs <- fnRs[match(sampleF, sampleR)]
sampleR <- sampleR[match(sampleF, sampleR)]

#checking if it worked
all(sampleF == sampleR)

#calculating errors 
errF <- learnErrors(fnFs, multithread=TRUE)
errR <- learnErrors(fnRs, multithread=TRUE)

#plotting errors 
plotErrors(errF, nominalQ=TRUE)

#turning in dada class objects 
dadaFs <- dada(fnFs, err=errF, multithread=TRUE)
dadaRs <- dada(fnRs, err=errR, multithread=TRUE)

#checking Dada class object 
dadaFs[[1]]

#merge pair reads 
mergers <- mergePairs(dadaFs, fnFs, dadaRs, fnRs, verbose=TRUE, maxMismatch = 1000)
# will get error is there is a sequence without a pair (one read)

#if want to see all merges: 
list(mergers)

#check merge df from first sample 
head(mergers[[1]])

#downloading merged reads as fasta files

#prep sequences
for (sample_name in names(mergers)) {
  seqs <- mergers[[sample_name]]$sequence
  
  if (length(seqs) == 0) next # ignore rows with 0 merges 
  
  new_name <- sub("_[^_]+$", "_merged", sample_name) #rename merged reads
  
  dna_seq <- DNAStringSet(seqs[1])
  names(dna_seq) <- new_name
  
  #turn into fasta  
  file_path <- file.path("C:\\Users\\Owner\\OneDrive\\Documents\\GW Lab\\PAN\\sequences\\c_merged",
                         paste0(new_name, ".fasta"))
  writeFasta(dna_seq, file = file_path)}

 