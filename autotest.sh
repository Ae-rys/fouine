#!/bin/bash

# une seule option, -v pour la verbosité de la sortie
# le premier argument est un choix parmi T1 T2 T3 T31 T4 T5 T6 T7 (cf. ci-dessous)
# le second argument est le fichier exécutable (fouine)

# usage: ./autotest.sh [-v] [T1T2T3T31T4T5T6T7] fouine

# This script compares the outputs of ocaml and fouine on the files of the
# relevant folders and print the files for which they differ in failures.txt
# The subfolders ManualOutput contains files that are not compiled by Ocaml. The
# fouine program should then output the content of file.out when executed on
# file.ml

# support verbose mode
while getopts "v" OPTION
do
  case $OPTION in
    v) _V=1
       ;;
  esac
done

function log () {
    if [[ $_V -eq 1 ]]; then
        echo -e "$@"
    fi
}
function logcat () {
    if [[ $_V -eq 1 ]]; then
        echo -n "'";cat "$@"; echo "'"
    fi
}

shift $((OPTIND-1))


case "$1" in
1) Folders=( "test/prof/T1-Coeur" );;
2) Folders=( "test/prof/T1-Coeur" "test/prof/T2-LetIn" );;
3) Folders=( "test/prof/T1-Coeur" "test/prof/T2-LetIn" "test/prof/T3-Fonctions" );;
31) Folders=( "test/prof/T1-Coeur" "test/prof/T2-LetIn" "test/prof/T3-Fonctions" "test/prof/T31-RecDef" );;
4) Folders=( "test/prof/T1-Coeur" "test/prof/T2-LetIn" "test/prof/T3-Fonctions" "test/prof/T31-RecDef" "test/prof/T4-References" );;
5) Folders=( "test/prof/T1-Coeur" "test/prof/T2-LetIn" "test/prof/T3-Fonctions" "test/prof/T31-RecDef" "test/prof/T4-References" "test/prof/T5-Exceptions" );;
6) Folders=( "test/prof/T1-Coeur" "test/prof/T2-LetIn" "test/prof/T3-Fonctions" "test/prof/T31-RecDef" "test/prof/T4-References" "test/prof/T5-Exceptions" "test/prof/T6-Couples" );;
7) Folders=( "test/prof/T1-Coeur" "test/prof/T2-LetIn" "test/prof/T3-Fonctions" "test/prof/T31-RecDef" "test/prof/T4-References" "test/prof/T5-Exceptions" "test/prof/T6-Couples" "test/prof/T7-Listes" );;
E) Folders=( "test/persos/T1" "test/persos/T2" "test/persos/T3" "test/persos/T31-funRec" "test/persos/T4-ref" "test/persos/T5" "test/persos/T6-couples" "test/persos/T7-lists" "test/persos/T8-semicolon");;
T) Folders=( "test/Type_checking/T1-Basic" "test/Type_checking/T2" "test/Type_checking/T3" "test/Type_checking/T4-ref" "test/Type_checking/T5" "test/Type_checking/T6-couples" "test/Type_checking/T7-lists" "test/Type_checking/T8-hard" "test/Type_checking/T31-funrec");;
TP) Folders=( "test/Type_checking/polymorph");;
*) echo "ERROR: Wrong first argument: $1 should be in [1 2 3 31 4 5 6 7 E T TP]";exit 1;;
esac

if [[ -x "$2" ]]
then
    Exe=$2
else
    echo "ERROR: Second argument '$2' is not executable or found"; exit 1
fi



function check_output(){
    log "process file: $i";
    
    timeout 20s ./"$Exe"  "$i" > /tmp/out.txt;
    
    if ! (cmp -s /tmp/ref.txt /tmp/out.txt)
    then
        echo -e "\twrong output in file: $i"; echo "$i" >> failures.txt;
        log "\t Ref output:";
        logcat /tmp/ref.txt;
        log "\t Fouine output:";
        logcat /tmp/out.txt;
        log "";
    fi
}


    
rm -f failures.txt; 
for fold in ${Folders[*]}; do

    echo "$fold Folder";
    
    for i in `ls $fold/*ml`; do
    
        cat preludeCaml.ml $i > /tmp/source.ml;
        ocaml -w -A /tmp/source.ml > /tmp/ref.txt
        
        check_output;
        
    done;
    
    
    for i in `ls $fold/ManualOutput/*ml 2>/dev/null`; do
        
        cp "${i%.*}.out" /tmp/ref.txt
        
        check_output;
        
    done;
    
    
    for i in `ls $fold/ShouldFail/*ml 2>/dev/null`; do
        
        log "process file: $i";
        rm -f /tmp/out.txt;
        ./"$Exe"  "$i" > /tmp/out.txt 2>&1;
        if !(grep --quiet "rror" /tmp/out.txt)
        then 
            echo -e "\tNo error in bug file: $i"; echo $i >> failures.txt;
            log "\t Fouine output:";
            logcat /tmp/out.txt;
            log "";
        fi
        
        
    done;
    
done;
