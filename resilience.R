######## Projet Resilience groupe 6

############# Début ###############

principale = function(chemin){

  
  ####Nous avons dû télécharger des packages (readr et lubridate),respectivement pour l'importation des fichers et 
  ###le traitement des informations concernant les dates de naissances.
  
  #### Chargement des packages
  
  library(readr) # readr contient des commmandes qui permet d'importer les fichiers
  
  library(lubridate) # lubridate contient des commandes qui permet de manipuler les dates et les durées
  
  ####### question1 : importation des données de façon dynamique ###############
  
  ###### importation des fichiers période du dossier ./ProjetResilience
  if(chemin=="./ProjetResilience"){
    files = list.files(chemin,pattern = "Periode",full.names = TRUE)
    peri = sapply(files, readr::read_delim)
    
    #### importation de tout les fichiers csv du dossier ./ProjetResilience
    liste = list.files(chemin,pattern = ".csv",full.names = TRUE)   
    #list.files() permet de lister les fichiers présentes dans un dossiers
    
    fichiers = sapply(liste,readr::read_delim) 
    # sapply() permet d'appliquer "read_delim" à "liste" # read_delim permet d'importer plusieur fichiers d'un seul coup
    
    #### fin d'importation
  }else{
    print("Entrez le bon chemin d'accès svp!!!!")
  }

  
  ##### fin question1
  
  ###création d'un tabeau pour les données des differentes périodes
  
  base_de_periode = peri$`./ProjetResilience/Periode_1_M.csv`[-1]
  for (i in 5:12) {
    base_de_periode = cbind.data.frame(base_de_periode,peri[[i]][-1])
  }
  for (i in 2:4) {
    base_de_periode = cbind.data.frame(base_de_periode,peri[[i]][-1])
  }
  ### nommination des colonnes du tableau des périodes base_de_periode
  nom_periode = paste("Periode",1,sep = "")
  for (i in 2:ncol(base_de_periode)) {
    nom_periode = c(nom_periode,paste("Periode",i,sep = ""))
  }
  colnames(base_de_periode) = nom_periode
  
  
  ##### Création d'un tableaux genérale contenant  tout les données concernant les officiers 
  
  issp = fichiers$`./ProjetResilience/Officiers_Genres_M.csv`[-1]
  for (i in 4:7) {
    if(i<7){
      issp = cbind.data.frame(issp,fichiers[[i]][-1])
    }else{
      issp = cbind.data.frame(issp,base_de_periode)
    }
  }
  ### nomination des colonnes 
  colnames(issp) = c("officiers_Genre","officiers_Grade","Nom","Prenoms","date_naissance",nom_periode)
  
  ############## issp contient tout les officiers_type leurs noms et les périodes les concernants
  
  ################# MANIPULATION des données de issp$date_naissance ################
  
   #####  transfomation des dates de naissances en date de R avec dmy() #############
  
  anniversaire = dmy(issp$date_naissance) # dmy() transforme les dates en jour-mois-année
  
  i_jeune = which(anniversaire==max(anniversaire))  # which(x) donne l'indice de l'élément le plus grand de x
  # i_jeune est l'indice du plus jeune officier
  
  ###### Création du  tableau du fichier periode
  
  periode.csv = peri$`./ProjetResilience/Periodes.csv`
  
  #### Le plus jeune officier#######
  
  question2 = function(chemin){
    print("Le/la plus jeune officier(ère) s'appelle ")
    print("")
    print(paste(issp$Nom[i_jeune],issp$Prenoms[i_jeune]))    # source de "i_jeune" se trouve dans la fonction principale
  }
  
  #### fin question2
  
  ### Le nombre d'officiers absents en une seule période ###########
  
  question3 = function(chemin){
    
    nb_absent_unefois = sum(rowSums(base_de_periode==0)==1) # rowSums(x) fais la somme des éléments de x suivants les lignes (très éfficace).
    print(paste("Le nombres d’officiers qui ont été absent pendant une seule période est :",nb_absent_unefois))
    
  }
  ### fin question3
  
  ##### Les officiers ayant participé à au moins 3 périodes d'opération en étant capitaine et infirmier ##########
  
  question4 = function(chemin){#
    
    print("Les officiers ayant participé à au moins 3 périodes d’opération en étant capitaine eT infirmier sont :")
    print("")
    r = TRUE
    for (i in 1:length(issp$officiers_Grade)) {
      if(issp$officiers_Grade[i]==2 && sum(base_de_periode[i,]==3)>=3){# cette boucle vérifie que l'officier ait le grade n°i = 2 et que son nombre de présences aux différentes périodes en temps que surveillant est au moins 3 et affiche ensuite son nom     
        r = FALSE
        print(paste(issp$Nom[i],issp$Prenoms[i]))
      }
    }
    if(r==TRUE){# Ici on vérifie si la valeur du booleen "r" est "True".Si c'est le cas, il n'y a pas d'officier remplissanssant les conditions précédentes.
      print("il n'y en a pas")
    }
  }
  
  #### fin question4
  
  ### Les officiers absents à toutes les périodes ######
  
  question5 = function(chemin){
    
    tout_abscent = FALSE
    print("Les officiers absents à toutes les périodes d’opération : ")
    print("")
    for (i in 1:nrow(base_de_periode)) {
      if(sum(base_de_periode[i,]==0)==length(base_de_periode)){ # ce paramètre vérifie si la somme de la ligne i du taleau base_de_periode est égal au nombre de colonne et renvoie le nom qui le correspond
        tout_abscent = TRUE
        print(paste(issp$Nom[i],issp$Prenoms[i]))
      }
    }
    if(tout_abscent == FALSE){# ce paramètre renvoie "il n'y en a pas" si le paramètre du haut n'est pas vérifier
      print("il n'y en a pas")
    }
  }
  ##### fin question5
  
  ### Le grade qui compte le plus d'officiers#######
  
  question6 = function(chemin){
    var_q6 = which( table( issp$officiers_Grade ) == max( table( issp$officiers_Grade ) ) ) # table(x) fait la distribution par effectifs de x   #which renvoie l'indice du plus grand élément de x
    # var_q6 est l'indice du grade qui est le plus fréquent
    print("le/les grade(s) qui compte (ent) le/les plus d'officier (s) est (sont) :")
    print("")
    print( fichiers$`./ProjetResilience/Grades.csv`$Grade[var_q6] )
    
  }
  
  #### fin question6
  
  #### Informations de la période qui a enrégistré le moins d'affluence ######
  
  question7 = function(chemin){
    var_q7 = which( margin.table( base_de_periode==0,2 )== max( margin.table( base_de_periode==0,2 ))) # recherche de l'indice du plus grand éffectif conditioner suivant les colonnes
    # var_q7 est l'indice de la période qui compte le plus d'officiers absents
    print("la période qui a enregistré le moins d’affluence est :")
    print("")
    print(paste(periode.csv$`Date debut`[var_q7],periode.csv$`Date fin`[var_q7],periode.csv$Libelle[var_q7]))
    
  }
  
  #### fin question7
  
  ### Le nombre de jours qui séparent les deux plus jeunes officiers de l'équipe
  
  question8 = function(chemin){
    if(length(i_jeune)>1){# si length()>1 alors il y a au moins deux dates de naissance pareille parmis les dates de naissances des officiers 
      print("le nombres de jours qui sépare les deux plus jeunes officiers est : 0")
    }else{
      var_q8 = max(anniversaire[-i_jeune]) # le deuxième plus jeune officier
      diff_jour = anniversaire[i_jeune] - var_q8 # la difference de jour entre les deux plus jeunes
      print(paste("le nombres de jours qui sépare les deux plus jeunes officiers est :",diff_jour))
    }
  }
  
  #### fin question8
  ####Âge médian et âge moyen#######
  question9 = function(chemin){
    
    annee_median =ymd(median(anniversaire)) # median(x) donne la mediane de x
    ####"ymd()" est une fonction de lubridate qui convertie en date sous le format année-mois-jour
    annee_moyenne =ymd(mean(anniversaire)) # mean(x) donne la moyenne de x
    annee_courant = Sys.Date() # sys.Date() donne la date courante
    age_median =round(time_length(interval(annee_median,annee_courant),"years"),2)
    ######la fonction "time_length" de lubridate nous permet de représenter la différence en années tout en prenant en compte les années bissextiles.
    age_moyen =round(time_length(interval(annee_moyenne,annee_courant),"years"),2)
    print(paste("l'âge median du groupe est",age_median,"ans"))
    print("")
    print(paste("l'âge moyen du groupe est",age_moyen,"ans"))
    
  }
  
  #### fin question9
  
  ##########Rôle avec le plus de présences##########
  question10 = function(chemin){
    
    role_presence = sum(base_de_periode==0)######Le nombre de personne ayant eu le role 0 (absent)
    for (i in 1:5) {
      role_presence = c(role_presence,sum(base_de_periode==i))########Création de vecteur comprennant le nombre d'occurence de chaque role
    }
    var_q10 = which(role_presence==max(role_presence)) # Recherche du role ayant eu le plus d'occurence
    print("Le rôle qui a le plus de présences sur toutes les périodes cumulées est : ")
    print("")
    print(fichiers$`./ProjetResilience/Roles.csv`$Role[var_q10])
  }
  
  #### fin question10
  
  ##### la période d'opération qui a enregistrée le plus de surveillant ######
  
  question11 = function(chemin){
    
    var_q11 = which(margin.table(base_de_periode==5,2)==max(margin.table(base_de_periode==5,2))) #On cherche l'éffectif des officiers ayant le role n°5 dans chaque périodes avec "margin.table" et on récherche ensuite le maximum parmi ces éffectifs trouvés.Toute cette procédure nous permettra de chercher l'indice du maximum avec la fonction "which"
    print("La période d’opérations qui a enregistré le plus de surveillants est :")
    print("")
    print(paste(periode.csv[var_q11,4],paste("( periode",var_q11," )",sep = "")))
  }
  
  ##### fin question11
  
  ##Le taux de participation minimum de chaque role lors des périodes#######
  
  question12 = function(chemin){
    
    for (i in fichiers$`./ProjetResilience/Roles.csv`$Numero) {
      
      var_q12 = round(100 * min( margin.table( base_de_periode==i,2 ) ) / nrow(base_de_periode), digits = 2) # round() arrondie les valeurs decimales
      print(paste("le taux de participation minimum de ",fichiers$`./ProjetResilience/Roles.csv`$Role[i+1],"lors des périodes d’opération est :",var_q12,"%"))
      print("")
    }
  }
  ###### fin question 12
  
  
  ##### l'officier qui a le plus long prénom ####
  question13 = function(chemin){
    
    nombre_char=nchar(gsub(" ","",issp$Prenoms)) ######nombre_char récupère le nombre de caractères des prénoms sans compter les espaces. gsub() permet de supprimer les espaces et de compter juste les lettres.
    var_q13 = which(nombre_char==max(nombre_char)) # nchar(x) compte le nombre de charactères de chaque éléments de x
    # var_q13 : l'indice du prénom qui compte le plus de charactères
    print("l’officier qui a le plus long prénom est :")
    print("")
    print(paste(issp$Nom[var_q13],issp$Prenoms[var_q13]))
    
  }
  
  ##### fin question13
  
  ### Répartition des officiers en fonction des genres dans un diagrame circulaire
  
  question14 = function(chemin){
    
    effectif_genre = table(issp$officiers_Genre)
    description_genre = fichiers$`./ProjetResilience/Genres.csv`$Genre
    frequence = round(100*prop.table(table(issp$officiers_Genre)),2)
    par(col.main = "blue",col.sub = "blue",bg = "grey",col.lab = "black")####Permet de personnaliser le graphique courant
    pie(effectif_genre,labels = frequence,main = "Répartition des officiers par genre",sub = "QUESTION 14",col = rainbow(length(effectif_genre)))
    # pie() donne le diagrame circulaire de la répartition des officiers par genre
    legend("topleft",description_genre,cex = 0.8,fill = rainbow(length(effectif_genre)))
    # legend() ajoute une legende à un graphique
    box() # trace un cadre autour de la figure courante
    
  }
  ####fin question14
  
  ####### Diagramme en bâton qui représente l'éffectif du nombre d'officier en fonction de chaque grade #########
  
  question15 = function(chemin){
    
    effectif_grade = table(issp$officiers_Grade)
    description_grade = fichiers$`./ProjetResilience/Grades.csv`$Grade
    par(col.main = "blue",col.sub = "blue",col.lab = "black",bg = "grey")
    barplot(effectif_grade,names.arg = description_grade,xlab = "Grades",
            ylab = "Effectifs d'officiers",col = c("gold","red","blue","black","green")
            ,main = "Répartition des officiers par grade",sub = "QUESTION 15",border = "black")
    box() #trace un cadre autour de la figure courante
    # barplot() crée un diagramme en bâton d'une donnée
    
  }
  ##### fin question15
  
  ##### Répartition du nombre des officiers en fonction de année de naissance dans un histogramme
  
  question16 = function(chemin){
    
    par(col.main = "blue",col.sub = "blue",bg="grey",col.lab = "black")## hist() donne l'histogramme des valeur d'une donnée
    hist(year(anniversaire) + 1,xlab = "Années de naissance",
         ylab = "Effectifs d'officiers",main = " Répartition des officiers par année de naissance",sub="QUESTION 16",
         col = "darkred",border = "white",breaks = c(min(year(anniversaire)):(max(year(anniversaire))+1)))
    #####"year" est une fonction du package lubridate qui permet de retourner juste les années des dates contenues dans la variable "anniversaire"
    box() #trace un cadre autour de la figure courante
  }
  ### fin question16
  
  ## reponse aux  differents questions
  print("")
  print("_________________________________________________________________________________________________________________")
  print("Reponse aux differentes questions")  
  print("________________________________________________________________________________________________________")
  print("  Reponse de la questions n°2")
  print("")
  question2()
  print(" ")
  print("________________________________________________________________________________________________________")
  print("Réponse de la question n°3")
  print("")
  question3()
  print("")
  print("________________________________________________________________________________________________________")
  print("Réponse de la question n°4")
  print("")
  question4()
  print("")
  print("________________________________________________________________________________________________________")
  print("Réponse de la question n°5")
  print("")
  question5()
  print("")
  print("________________________________________________________________________________________________________")
  print("Réponse de la question n°6")
  print("")
  question6()
  print("")
  print("________________________________________________________________________________________________________")
  print("Réponse de la question n°7")
  print("")
  question7()
  print("")
  print("________________________________________________________________________________________________________")
  print("Réponse de la question n°8")
  print("")
  question8()
  print("")
  print("________________________________________________________________________________________________________")
  print("Réponse de question n°9")
  print("")
  question9()
  print("")
  print("________________________________________________________________________________________________________")
  print("Réponse de la question n°10")
  print("")
  question10()
  print("")
  print("________________________________________________________________________________________________________")
  print("Réponse de la question n°11")
  print("")
  question11()
  print("")
  print("________________________________________________________________________________________________________")
  print("Réponse de la question n°12")
  print("")
  question12()
  print("")
  print("________________________________________________________________________________________________________")
  print("Réponse de la question n°13")
  print("")
  question13()
  print("")
  print("________________________________________________________________________________________________________")
  print("")
  print("La réponse de la question n°14 se situe dans Plots")
  question14()
  print("")
  print("La réponse de la question n°15 se situe dans Plots")
  question15()
  print("")
  print("La réponse de la question n°16 se situe dans PlotS")
  question16()
  print("")
  print("Fin des réponses aux questions")
  
}

###fin de principale

#fin du projet

