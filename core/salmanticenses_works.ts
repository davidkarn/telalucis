// The Salmanticenses' (the Discalced Carmelites of Salamanca's) Cursus
// Theologicus, their commentary on the Summa, in Palmé's edition (Paris,
// 1870-1883, 20 tomes), OCR'd with surya a tome at a time
// (../latin_pdfs; corrected with correct-ocr --keep-forms), as one book:
// its pages numbered as Palmé numbers them in each tome, cited with the
// tome ([volume 13, page 245], edition "Palmé"), and placed by the running
// heads and headings (see core/salmanticenses_pages.ts). The sixth tome
// (treatises XI-XII) isn't held. Their Cursus Theologiae Moralis is another
// work, not held. Pure data.

export const SALMANTICENSES = 'Salmanticenses';

export const SALMANTICENSES_ID = 'salmanticenses-cursus-theologicus';

export const SALMANTICENSES_DIR = '../latin_pdfs';

export const PALME = 'Palmé';

// A tome's scans: its surya results folder, the tome, the treatise its text
// begins in, and its scans from its first page of text to its last (before
// its index)
export type SalmanticensesRun = {
  results: string, tome: number, treatise: number, firstScan: number, lastScan: number,
};

const run = (
  results: string, tome: number, treatise: number, firstScan: number, lastScan: number,
): SalmanticensesRun => ({ results, tome, treatise, firstScan, lastScan });

export const SALMANTICENSES_WORK = {
  id:    SALMANTICENSES_ID,
  title: 'Cursus Theologicus',
  url:   'https://archive.org/details/collegiisalmanti01anto',
  runs:  [
    run('theologicus1_vol01_collegiisalmanti01anto', 1, 1, 105, 774),
    run('theologicus2_vol02_collegiisalmanti02anto', 2, 4, 21, 508),
    run('theologicus3_vol03_collegiisalmanti03anto', 3, 6, 17, 777),
    run('theologicus4_vol04_collegiisalmanti04anto', 4, 7, 21, 854),
    run('theologicus5_vol05_collegiisalmanti05anto', 5, 8, 19, 563),
    run('theologicus6_vol07_collegesalmantic0007vari', 7, 13, 17, 612),
    run('theologicus7_vol08_collegiisalmanti08anto', 8, 13, 17, 538),
    run('theologicus8_vol09_collegiisalmanti09anto', 9, 14, 23, 810),
    run('theologicus9_vol10_collegiisalmanti10anto', 10, 14, 21, 892),
    run('theologicus10_vol11_collegiisalmanti11anto', 11, 17, 7, 612),
    run('theologicus11_vol12_collegiisalmanti12anto', 12, 19, 15, 586),
    run('theologicus12_vol13_collegiisalmanti13anto', 13, 21, 15, 726),
    run('theologicus13_vol14_collegiisalmanti14anto', 14, 21, 11, 640),
    run('theologicus14_vol15_salmanticensescu0015vari', 15, 21, 13, 636),
    run('theologicus15_vol16_collegiisalmanti16anto', 16, 21, 15, 760),
    run('theologicus16_vol17_collegiisalmanti17anto', 17, 22, 15, 680),
    run('theologicus17_vol18_collegiisalmanti18anto', 18, 23, 19, 876),
    run('theologicus18_vol19_collegiisalmanti19anto', 19, 24, 19, 856),
    run('theologicus19_vol20_collegiisalmanti20anto', 20, 24, 21, 818),
  ],
};
