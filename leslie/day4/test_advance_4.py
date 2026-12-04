import pytest
from advance_4_script import nombre_instruction_fichier
from advance_4_script import taille_paterne_ligne
from pathlib import Path

def test_code_rempli():
    chemin_test1 =Path(__file__).parent/"day4_test_1.txt" #3
    assert nombre_instruction_fichier(chemin_test1) == 3

def test_code_truncate():
    chemin_test2 =Path(__file__).parent/"day4_test_2.txt" #2
    assert nombre_instruction_fichier(chemin_test2) == 2

    chemin_test5 =Path(__file__).parent/"day4_test_5.txt" #1
    assert nombre_instruction_fichier(chemin_test5) == 1

    chemin_test6 =Path(__file__).parent/"day4_test_6.txt" #1
    assert nombre_instruction_fichier(chemin_test6) == 1


def test_code_withwildcard():
    chemin_test3 =Path(__file__).parent/"day4_test_3.txt" #5
    chemin_test4 =Path(__file__).parent/"day4_test_4.txt" #4

    assert nombre_instruction_fichier(chemin_test3) == 5
    assert nombre_instruction_fichier(chemin_test4) == 4

def test_code_all_file():
    chemin_test =Path(__file__).parent/"day4_test.txt"  #16
    assert nombre_instruction_fichier(chemin_test) == 16


if __name__=="__main__":
    pytest.main([__file__, "-v"])