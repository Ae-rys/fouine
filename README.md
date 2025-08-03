# Ce que couvre notre fouine : La répartition des tâches

## Déroulé chronologique

1. **Estéban** a fait `let .. in ..` et `(fun _ -> _)`
2. **Jarod** a fait `let rec f ..`
3. **Estéban** a implémenté les **refs**
4. **Estéban** a implémenté les **tuples**, `try with` et **Exception**
5. **Jarod** a implémenté les **listes**, `match with`
6. **Estéban** a implémenté l'**affichage**
7. **Estéban** et **Jarod** ont pleuré sur les **tuples**

> **Note** : Bien que le rapport ci-dessus semble linéaire, il est important de souligner que de nombreuses implémentations ont été modifiées au fil du temps. Elles ont été ajustées par l'un ou l'autre pour mieux correspondre aux exigences ou pour résoudre des problèmes.

## Modifications importantes

- **Let rec** : Après des discussions et des difficultés d'implémentation, le problème a été résolu en coopération.
- **Listes** : Modifiées par Estéban pour que `[1;2]` ne soit pas ambigu et que `[h,q]` soit un mot.
- **Réfs** : Modifiées par Jarod pour que `!(if true then x else y)` soit valide.
- **Tuples** : Un problème persiste avec `( (1,2),(1,2))`, qui se parse en `((1,2),1,2)`. Bien que ce problème ne soit pas résolu, de belles tentatives ont été faites par les deux élèves.
- **Match with** : L'implémentation de Jarod reprend les motifs définis par Estéban.
- De même, `let rec f ..` reprend let in et fun.
- **D'autres modifications mineures**.

Nous invitons le lecteur à consulter les tests qui mettent en avant l'amélioration progressive de la fouine.

---

## Les défauts de notre fouine

Le seul vilain défaut constaté de notre fouine a été résolu à 00h14.
Seul l'état d'ensommeillement a permi une telle prouesse.

Pour des détails plus fins, comme le comportement du `match with` qui ne renvoie pas d'erreur sur un motif mal formé lorsqu'il n'y accède pas, les élèves sont convaincus qu'ils peuvent implémenter une version de la fouine plus fidèle à OCaml, sans alourdir leur code.

Enfin, les élèves n'ont pas implémenté de quoi lancer leurs tests, mais ont fait le choix de les mettre à part, pour que le correcteur puisse plus facilement y accéder. Ils lui assurent la bonne correction.

---

## Problèmes liés à la gestion de GitLab

En raison d'une mauvaise gestion de GitLab, nous n'avons pas conservé les versions précédentes au fur et à mesure des mises à jour. Nous avons ainsi perdu certains tests.
  

## Correction du 11 avril.

On a utilisé Gitlab de manière stylée.
On a séparé les tests du professeur et les nôtres. Par ailleurs, pour tester tous nos tests d'un coup il suffit de `dune build ` puis de faire `./autotest.sh E fouine` 
(Sauf ceux dans les répertoire ShouldFail, dont on assure qu'ils failent).
On a ajouté les tests proposés par le professeur, 
de plus, on a corrigé le `TRY _ WITH E `, en ajoutant le non-terminal exception.
Et on en a profité pour rendre || paresseux.