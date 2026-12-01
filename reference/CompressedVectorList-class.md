# Compressed Vectors

Bioconductor's IRanges package supports a variaty of "Compressed\*List"
variants such as "CompressedIntegerList" or "CompressedCharacterList",
etc. Instead of defining a specific class for all subclasses, the
"CompressedVectorList" class is the non-Virtual version of
"CompressedAtomicList".
