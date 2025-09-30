library(seqinr) #for reading FASTA formatted data files 
sink('FaruqueJess_PS2_output.txt') #for writing to an output file 

#insert file path 
#filepath = "~/Desktop/PUBH6860_PrinciplesofBioinformatics/Problem Sets/P2/P2.fasta"
#filepath = "~/Desktop/PUBH6860_PrinciplesofBioinformatics/Lab1/lab1.fasta"

#revised 
#filepath = readline(prompt = "Insert your file path:")

# READING the FASTA file
p2file = read.fasta(filepath, seqtype = "DNA") 
#p2file

# str(p2file) #this is a list, so we can use length() to find num of sequences
num_sequences = length(p2file) # There are seven sequences to analyze


# CALCULATE the frequency of nucleotides in EACH sequence, across ALL samples
  # frequency should be a number btwn 0 and 1
  # print out the ATGC's frequency for each sequence and across all samples
  # Source: https://davetang.org/muse/2013/05/09/using-the-r-seqinr-package/

# made a function to calculate frequencies 
# assigned the variables grosscount and grosstotal to calculate nucleotide frequencies across all sequences
#grosscount = 0 
#grosstotal = 0 
freq_func <- function() {
  grosscount = 0 
  grosstotal = 0 
  for (i in 1:num_sequences) {
    seq = p2file[[i]]
    header = getAnnot(seq) #this function returns the header of a sequence
    count = count(seq, 1) #1 as the second arg because we are only counting individual nucleotides
    grosscount = grosscount + count
    total = sum(count)
    grosstotal = grosstotal + total
    freq = count/total
    cat(header, "\n") 
    # use cat function for concatentation in R!
    cat("A = ", freq[1], "\n")
    cat("T = ", freq[4], "\n")
    cat("G = ", freq[3], "\n")
    cat("C = ", freq[2], "\n\n")
  }
  print("Overall results:")
  grossfreq = grosscount/grosstotal
  cat("A = ", grossfreq[1], "\n")
  cat("T = ", grossfreq[4], "\n")
  cat("G = ", grossfreq[3], "\n")
  cat("C = ", grossfreq[2], "\n")
}

freq_func()

# WRITE 2 an output file the frequencies of the nucleotides in each seq and across all sequences
# b.	Save it as a ([YourName]_PS2_output.txt/csv/tsv/pdf) file, submit it with you R code together to blackboard
# Source: http://www.cookbook-r.com/Data_input_and_output/Writing_text_and_output_from_analyses_to_a_file/

#stop writing to file
sink()

# append outputs to file 
sink('FaruqueJess_PS2_output.txt', append = T)
sink()