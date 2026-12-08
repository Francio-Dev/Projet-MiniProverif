# Projet-MiniProverif


Le Squelette du Projet à deja été préimplementé par un professeur de l'université de Renne(France).

dDnc Quand je dis squelette je parle essentiellement des dossiers :
    -syntax
    -read
    -Main(le debut uniquement)

# Fonctions Principales :

# Fonctionnement du moteur de résolution et de saturation

Dans ce projet, j'ai implémenté un vérificateur de clauses de Horn par résolution
par sélection pour analyser le secret de messages dans des protocoles
cryptographiques.
Les fonctions de selection et de resolution (select et resol)
Afin de ne pas charger nos fonctions, on a cree et utilisé beaucoup de fonction
tierse : (verif_rep, unionT, subterm, freshrule, suppD etc... )
chacune d’elles sont expliqué sous format commentaire dans le projet.

• select :  j'ai défini la fonction de sélection en appliquant la strategie vue en cours.
On parcourt la liste des hypothèses d'une règle : dès qu'on trouve un atome dont
l'argument est un terme complexe (de la forme Fun(...)), on le sélectionne. Si toutes
les hypothèses n'ont que des variables simples (Var), on sélectionne alors la
conclusion de la règle.

• resol : On calcule la résolution entre deux clauses R1 et R2. On s'assure d'abord de
rafraîchir les variables de la seconde règle pour éviter les collisions de noms. Ensuite,
on vérifie que l'unification porte bien entre la conclusion de l'une et une hypothèse
sélectionnée de l'autre. On interdit strictement la résolution sur une variable libre
pour éviter d'instancier des termes arbitraires.

La Saturation (satur)
Pour construire l'ensemble saturé des règles, on a procédé par étapes :

1. resol_l1 : On croise une règle donnée avec une liste de règles existantes dans les
deux sens (R1 sur R2 et R2 sur R1).

2. resol_l2 : On effectue le produit croisé entre l'ensemble des règles récemment
découvertes (news) et l'ensemble de toutes les règles connues (alls). Cette approche
semi-naïve évite de recalculer des résolutions déjà effectuées aux tours précédents.

3. satur_step et satur : À chaque étape, on nettoie les règles générées (suppression
des doublons d'hypothèses, élimination des variables mortes absentes de la
conclusion, et retrait des tautologies). On normalise ensuite les variables

(normalize_rule) pour gérer l'alpha-équivalence et filtrer les règles déjà enregistrées.
On répète ce processus jusqu'à ce qu'aucune nouvelle règle ne soit produite.

# Vérification de la propriété de secret (check_i)

Pour vérifier si un message m reste secret ou non :
• On filtre d'abord les règles résolues issues de la première saturation (Csolved).
• On crée une règle cible de la forme att(m) => att*(m) avec un prédicat frais « att* ».
• On lance une seconde saturation sur l'union de la règle cible et de Csolved.
• Enfin, dans check_i, on cherche si une clause sans hypothèse de la forme « att(m) =>
att*(m) » a été dérivée. Si c'est le cas, cela signifie que l'attaquant peut apprendre m
(m est LEAKED) ; sinon, le message est protégé (m est SECRET).

# Difficultés rencontrées et choix d'implémentation

Au cours du développement, j'ai été confronté à des problèmes majeurs de boucles
infinies et d'explosion combinatoire, principalement lors de l'analyse de règles
contenant des destructeurs et constructeurs de paires (pair) ou de chiffrements.
Pour surmonter ces blocages :
• j'ai nettoyé les hypothèses en supprimant les variables libres n'apparaissant pas
dans la conclusion, conformément aux indications du sujet.
• j'ai eu recours à l'Intelligence Artificielle pour concevoir les fonctions de contrôle
de taille term_depth et rule_depth. Ces fonctions permettent d'évaluer la
profondeur maximale des termes dans une règle et de rejeter les règles dépassant
une certaine limite (fixée à 8), ce qui coupe immédiatement la construction infinie de
termes emboîtés (type pair(pair(...))).

4. Résultats des tests et conclusion
On a validé notre implémentation sur les exemples du sujet :
• example.pif : On a confirmé que la saturation et les requêtes de base fonctionnent
correctement (secret ressort en SECRET et leak en LEAKED).
• nsl.pif :
Sur le protocole Needham-Schroeder-Lowe, notre outil identifie correctement que le nonce de l'initiateur NA est dérivable par l'attaquant
(att(na) => LEAKED), tandis que le nonc NB reste strictement protégé (att(nb) => SECRET).