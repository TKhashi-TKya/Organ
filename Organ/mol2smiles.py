import sys
from rdkit import Chem

input = sys.argv[1]

if input.endswith(".mol"):
    mol = Chem.MolFromMolFile(input)
    if mol is None:
        raise ValueError("Failed to read molfile.")
else:
    mol = Chem.MolFromSmiles(input)
    if mol is None:
        raise ValueError("Failed to parse SMILES.")

thiol = Chem.MolFromSmarts("[SH]")
matches = mol.GetSubstructMatches(thiol)
if len(matches) != 1:
    raise ValueError("There must be only one thiol group.")

s_idx = matches[0][0]
smiles = Chem.MolToSmiles(mol, canonical=True, rootedAtAtom=s_idx)

print(smiles)