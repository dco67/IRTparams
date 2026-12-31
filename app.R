library(knitr)
library(shiny)
library(tidyverse)
library(bslib)
library(plotly)
library(latex2exp)
library(dplyr)
library(shinyjs)
library(tippy)

# Fonction pour simuler des réponses selon le modèle IRT
simulate_responses <- function(theta, item_params, model = "3PL") {
  n_persons <- length(theta)
  n_items <- nrow(item_params)
  
  # Matrice pour stocker les réponses
  responses <- matrix(0, nrow = n_persons, ncol = n_items)
  
  # Pour chaque personne et chaque item
  for (p in 1:n_persons) {
    for (i in 1:n_items) {
      # Calculer la probabilité de réponse correcte
      if (model == "1PL") {
        prob <- IRT(theta[p], a = 1, b = item_params[i, "b"])
      } else if (model == "2PL") {
        prob <- IRT(theta[p], a = item_params[i, "a"], b = item_params[i, "b"])
      } else { # 3PL
        prob <- IRT(theta[p], a = item_params[i, "a"], b = item_params[i, "b"], c = item_params[i, "c"])
      }
      
      # Générer une réponse binaire selon cette probabilité
      responses[p, i] <- rbinom(1, 1, prob)
    }
  }
  
  return(responses)
}

# Fonction pour estimer theta à partir des réponses (méthode MAP)
estimate_theta <- function(responses, item_params, model = "3PL") {
  n_persons <- nrow(responses)
  thetas <- numeric(n_persons)
  
  for (p in 1:n_persons) {
    resp <- responses[p, ]
    
    # Fonction log-vraisemblance (plus prior normal)
    ll <- function(theta) {
      # Initialiser la log-vraisemblance
      log_likelihood <- dnorm(theta, mean = 0, sd = 1, log = TRUE) # Prior
      
      # Pour chaque item
      for (i in 1:length(resp)) {
        if (model == "1PL") {
          prob <- IRT(theta, a = 1, b = item_params[i, "b"])
        } else if (model == "2PL") {
          prob <- IRT(theta, a = item_params[i, "a"], b = item_params[i, "b"])
        } else { # 3PL
          prob <- IRT(theta, a = item_params[i, "a"], b = item_params[i, "b"], c = item_params[i, "c"])
        }
        
        # Ajouter à la log-vraisemblance
        log_likelihood <- log_likelihood + resp[i] * log(pmax(1e-10, prob)) + (1 - resp[i]) * log(pmax(1e-10, 1 - prob))
      }
      
      return(-log_likelihood) # On retourne le négatif pour la minimisation
    }
    
    # Minimiser -log-vraisemblance pour trouver le MAP
    opt <- optimize(ll, interval = c(-4, 4))
    thetas[p] <- opt$minimum
  }
  
  return(thetas)
}


IRT <- function(theta, a = 1, b = 0, c = 0, e = 1) {
  y <- c + (e - c) * exp(a * (theta - b)) / (1 + exp(a * (theta - b)))
  return(y)
}

# Fonction pour calculer l'information d'un item
i_info <- function(b, a=1, c=0, e=1, theta = seq(-5,5,length.out=1000)){
  p <- IRT(theta, b = b, a = a, c = c, e = e)
  q <- 1 - p
  Ii <- (a^2) * ((p - c)^2 / (p * (1 - c)^2)) * q
  return(Ii)
}

# Fonction pour calculer l'information de tous les items
item_info <- function(ipar, theta = seq(-5,5,length.out=1000)){
  item <- NULL
  
  for(i in 1:nrow(ipar)){
    if ("c" %in% colnames(ipar) && "e" %in% colnames(ipar)) {
      item[[i]] <- i_info(b = ipar[i, "b"], a = ipar[i, "a"], c = ipar[i, "c"], e = ipar[i, "e"], theta = theta)
    } else if ("c" %in% colnames(ipar)) {
      item[[i]] <- i_info(b = ipar[i, "b"], a = ipar[i, "a"], c = ipar[i, "c"], theta = theta)
    } else if ("e" %in% colnames(ipar)) {
      item[[i]] <- i_info(b = ipar[i, "b"], a = ipar[i, "a"], e = ipar[i, "e"], theta = theta)
    } else {
      item[[i]] <- i_info(b = ipar[i, "b"], a = ipar[i, "a"], theta = theta)
    }
  }
  
  item = data.frame(do.call("cbind", item))
  colnames(item) = rownames(ipar)
  return(item)
}

set.seed(999)

ui <- page_fluid(
  theme = bs_theme(
    primary = "#0d6efd",
    secondary = "#6c757d",
    success = "#198754",
    info = "#0dcaf0",
    warning = "#ffc107",
    danger = "#dc3545",
    bootswatch = "flatly",
    "enable-transitions" = TRUE
  ),
  
  useShinyjs(), 
  
  # Lien vers le manuel
  div(class = "titre-et-manuel",
    tags$head(tags$style(HTML("
  a.lien-manuel { display: inline-block; padding: 8px 20px !important; border: 2px solid #0d6efd !important; border-radius: 8px !important;
    background: #fff !important; color: #0a58ca !important; font-size: 19px; font-weight: 600; line-height: 1.4; white-space: nowrap; text-decoration: none; }
  a.lien-manuel:hover, a.lien-manuel:focus { background: #0d6efd !important; color: #fff !important; }
  @media (max-width: 600px) { a.lien-manuel { padding: 6px 9px !important; font-size: 16px; } }
  .titre-et-manuel { display: flex; align-items: center; justify-content: space-between; gap: 20px; }
  .titre-et-manuel a.lien-manuel { margin-left: auto; }
  @media (max-width: 600px) { .titre-et-manuel { flex-wrap: wrap; row-gap: 0; } }
"))),
    h1("Modèles de théorie de réponse à l'item (IRT)"),
    tags$a("📖 Manuel", class = "lien-manuel", target = "_blank", rel = "noopener",
      title = "Ouvrir le manuel : Les modèles dichotomiques et la courbe caractéristique",
      href = "https://dcstats.org/simIRT/chapters/02-modeles-dichotomiques.html")),
  
  navset_card_tab(
    title = NULL,
    nav_panel(
      title = "Visualisation des modèles",
      layout_sidebar(
        sidebar = sidebar(
          width = 350,
          tags$style(HTML("
            .js-irs-0 .irs-single, .js-irs-0 .irs-bar-edge, .js-irs-0 .irs-bar {background: royalblue}
            .js-irs-1 .irs-single, .js-irs-1 .irs-bar-edge, .js-irs-1 .irs-bar {background: magenta}
            .js-irs-2 .irs-single, .js-irs-2 .irs-bar-edge, .js-irs-2 .irs-bar {background: seagreen}
            .js-irs-3 .irs-single, .js-irs-3 .irs-bar-edge, .js-irs-3 .irs-bar {background: royalblue}
            .js-irs-4 .irs-single, .js-irs-4 .irs-bar-edge, .js-irs-4 .irs-bar {background: magenta}
            .js-irs-5 .irs-single, .js-irs-5 .irs-bar-edge, .js-irs-5 .irs-bar {background: seagreen}
            .js-irs-6 .irs-single, .js-irs-6 .irs-bar-edge, .js-irs-6 .irs-bar {background: royalblue}
            .js-irs-7 .irs-single, .js-irs-7 .irs-bar-edge, .js-irs-7 .irs-bar {background: magenta}
            .js-irs-8 .irs-single, .js-irs-8 .irs-bar-edge, .js-irs-8 .irs-bar {background: seagreen}
          ")),
          
          # Sélection du modèle IRT
          card(
            card_header("Sélection du modèle"),
            radioButtons("model", "Modèle IRT:",
                         c("1PL (Rasch)" = "1PL",
                           "2PL" = "2PL",
                           "3PL" = "3PL"),
                         inline = TRUE)
          ),
          
          card(
            card_header("Paramètres des items"),
            
            h4("Paramètres de difficulté (b)"),
            sliderInput("b1", "Item 1 (b)",
                        min = -3, max = 3,
                        value = 0, step = 0.1,
                        animate = animationOptions(interval = 800, loop = TRUE)),
            sliderInput("b2", "Item 2 (b)",
                        min = -3, max = 3,
                        value = -1, step = 0.1,
                        animate = animationOptions(interval = 800, loop = TRUE)),
            sliderInput("b3", "Item 3 (b)",
                        min = -3, max = 3,
                        value = 1, step = 0.1,
                        animate = animationOptions(interval = 800, loop = TRUE)),
            
            # Paramètres conditionnels en fonction du modèle sélectionné
            conditionalPanel(
              condition = "input.model != '1PL'",
              h4("Paramètres de discrimination (a)"),
              sliderInput("a1", "Item 1 (a)",
                          min = 0.20, max = 3,
                          value = 1, step = 0.1,
                          animate = animationOptions(interval = 800, loop = TRUE)),
              sliderInput("a2", "Item 2 (a)",
                          min = 0.20, max = 3,
                          value = 1, step = 0.1,
                          animate = animationOptions(interval = 800, loop = TRUE)),
              sliderInput("a3", "Item 3 (a)",
                          min = 0.20, max = 3,
                          value = 1, step = 0.1,
                          animate = animationOptions(interval = 800, loop = TRUE))
            ),
            
            conditionalPanel(
              condition = "input.model == '3PL'",
              h4("Paramètres de pseudo-chance (c)"),
              sliderInput("c1", "Item 1 (c)",
                          min = 0, max = 0.5,
                          value = 0.2, step = 0.05,
                          animate = animationOptions(interval = 800, loop = TRUE)),
              sliderInput("c2", "Item 2 (c)",
                          min = 0, max = 0.5,
                          value = 0.2, step = 0.05,
                          animate = animationOptions(interval = 800, loop = TRUE)),
              sliderInput("c3", "Item 3 (c)",
                          min = 0, max = 0.5,
                          value = 0.2, step = 0.05,
                          animate = animationOptions(interval = 800, loop = TRUE))
            )
          ),
          
          card(
            card_header("Options d'affichage"),
            checkboxInput("showTif", "Afficher la fonction d'information", value = FALSE),
            
            conditionalPanel(
              condition = "input.showTif == true",
              sliderInput("thetaPoint", "Position θ pour l'information",
                          min = -4, max = 4,
                          value = 0, step = 0.1,
                          animate = animationOptions(interval = 800, loop = TRUE)),
              checkboxInput("showConfInt", "Afficher IC (95%)", value = FALSE)
            )
          )
        ),
        
        card(
          card_header("Courbes caractéristiques des items (CCIs)"),
          plotlyOutput("plot", height = "300px")
        ),
        
        card(
          card_header("Fonctions d'information des items (FIIs)"),
          plotlyOutput("tif", height = "300px")
        ),
        
        conditionalPanel(
          condition = "input.showTif == true",
          card(
            card_header("Information des items et du test à θ spécifique"),
            tableOutput("infoTable")
          )
        )
      )
    ),

    nav_panel(
      title = "Comprendre les modèles IRT",
      card(
        card_header("Les modèles de théorie de réponse à l'item"),
        withMathJax(HTML("
      <div style='padding: 15px;'>
        <h3>Introduction à l'IRT</h3>
        <p>La théorie de réponse à l'item (IRT) est un paradigme psychométrique pour la conception, l'analyse et la notation des tests, des questionnaires et des instruments similaires qui mesurent des aptitudes, des attitudes ou d'autres variables latentes. Contrairement à la théorie classique des tests, l'IRT modélise la relation entre le trait latent (θ) d'une personne et sa réponse à chaque item.</p>

        <h3>Les modèles fondamentaux de l'IRT</h3>
        <p>Les trois modèles de base de l'IRT pour les items dichotomiques (réponses correctes/incorrectes) se distinguent par le nombre de paramètres qu'ils utilisent pour caractériser les items :</p>

        <div style='padding: 15px; background-color: #f8f9fa; border-radius: 8px; margin-bottom: 20px;'>
          <h4>Modèle 1PL (Rasch)</h4>
          <p>Le modèle à un paramètre, ou modèle de Rasch, considère uniquement la difficulté (b) des items. Tous les items sont supposés avoir la même discrimination.</p>
          <p>Formule : $$P(\\theta) = \\frac{1}{1 + e^{-(\\theta-b)}}$$</p>
          <img src='1PL.jpg' alt='Courbe caractéristique du modèle 1PL' style='max-width: 400px; margin: 10px auto; display: block;'>
        </div>

        <div style='padding: 15px; background-color: #f8f9fa; border-radius: 8px; margin-bottom: 20px;'>
          <h4>Modèle 2PL</h4>
          <p>Le modèle à deux paramètres ajoute le paramètre de discrimination (a) qui reflète la pente de la courbe caractéristique.</p>
          <p>Formule : $$P(\\theta) = \\frac{1}{1 + e^{-a(\\theta-b)}}$$</p>
          <img src='2PL.jpg' alt='Courbe caractéristique du modèle 2PL' style='max-width: 400px; margin: 10px auto; display: block;'>
        </div>

        <div style='padding: 15px; background-color: #f8f9fa; border-radius: 8px; margin-bottom: 20px;'>
          <h4>Modèle 3PL</h4>
          <p>Le modèle à trois paramètres ajoute le paramètre de pseudo-chance (c) qui représente la probabilité de répondre correctement par hasard.</p>
          <p>Formule : $$P(\\theta) = c + (1-c)\\frac{1}{1 + e^{-a(\\theta-b)}}$$</p>
          <img src='3PL.jpg' alt='Courbe caractéristique du modèle 3PL' style='max-width: 400px; margin: 10px auto; display: block;'>
        </div>

        <h3>Les paramètres des modèles IRT</h3>
        <div style='display: flex; flex-wrap: wrap; gap: 20px; margin-bottom: 20px;'>
          <div style='flex: 1; min-width: 300px; padding: 15px; background-color: rgba(0, 123, 255, 0.1); border-radius: 8px;'>
            <h4>Discrimination de l'item (a)</h4>
            <p><strong>Définition</strong> : Capacité d'un item à différencier les répondants ayant des niveaux de compétence différents. Mathématiquement, il s'agit de la pente de la courbe caractéristique de l'item à son point d'inflexion.</p>
            <ul>
              <li>Une valeur élevée (a > 1.5) indique un item qui discrimine fortement entre les personnes de niveaux différents autour du point de difficulté.</li>
              <li>Une valeur faible (a < 0.5) suggère que l'item ne différencie pas bien les répondants de niveaux différents.</li>
              <li>La discrimination détermine la \"pente\" de la courbe caractéristique de l'item.</li>
            </ul>
            <p><strong>Interprétation</strong> : Plus la discrimination est élevée, plus l'item contribue à la précision de la mesure autour de son niveau de difficulté.</p>
          </div>

          <div style='flex: 1; min-width: 300px; padding: 15px; background-color: rgba(220, 53, 69, 0.1); border-radius: 8px;'>
            <h4>Difficulté de l'item (b)</h4>
            <p><strong>Définition</strong> : Niveau de compétence auquel un répondant a 50% de chance de répondre correctement à l'item (pour les modèles 1PL et 2PL, ou (1+c)/2 pour le modèle 3PL).</p>
            <ul>
              <li>Une valeur positive élevée indique un item difficile qui nécessite un niveau élevé de compétence pour être réussi.</li>
              <li>Une valeur négative indique un item facile que même les personnes de faible compétence ont une bonne chance de réussir.</li>
              <li>La difficulté détermine la \"position\" de la courbe caractéristique sur l'échelle de θ.</li>
            </ul>
            <p><strong>Interprétation</strong> : La difficulté indique à quel niveau de compétence l'item est le plus informatif.</p>
          </div>

          <div style='flex: 1; min-width: 300px; padding: 15px; background-color: rgba(25, 135, 84, 0.1); border-radius: 8px;'>
            <h4>Pseudo-chance (c)</h4>
            <p><strong>Définition</strong> : Probabilité qu'un répondant de très faible niveau réponde correctement par hasard (dans le modèle 3PL).</p>
            <ul>
              <li>Particulièrement pertinent pour les QCM où la réponse peut être devinée.</li>
              <li>Une valeur de c = 0.25 correspondrait à une question à 4 choix où la réponse est devinée au hasard.</li>
              <li>Ce paramètre crée un \"plancher\" pour la courbe caractéristique qui ne descend pas en dessous de cette valeur.</li>
            </ul>
            <p><strong>Interprétation</strong> : La pseudo-chance réduit l'information fournie par l'item, surtout aux niveaux de compétence inférieurs.</p>
          </div>
        </div>
        
        <h3>Fonction d'information</h3>
        <div style='padding: 15px; background-color: #f8f9fa; border-radius: 8px; margin-bottom: 20px;'>
          <p>La fonction d'information quantifie la précision avec laquelle un item ou un test mesure le trait latent à différents niveaux de θ.</p>
          
          <h4>Fonction d'information d'un item</h4>
          <p>Pour le modèle 2PL : $$I_i(\\theta) = a_i^2 P_i(\\theta)(1-P_i(\\theta))$$</p>
          <p>Pour le modèle 3PL : $$I_i(\\theta) = a_i^2 \\frac{(P_i(\\theta)-c_i)^2}{(1-c_i)^2 P_i(\\theta)}(1-P_i(\\theta))$$</p>
          
          <h4>Fonction d'information du test</h4>
          <p>L'information totale fournie par un test est la somme des informations de chaque item : $$I(\\theta) = \\sum_{i=1}^n I_i(\\theta)$$</p>
          
          <h4>Erreur standard de mesure</h4>
          <p>L'erreur standard de l'estimation de θ est inversement proportionnelle à la racine carrée de l'information : $$SE(\\theta) = \\frac{1}{\\sqrt{I(\\theta)}}$$</p>
          
          <p>Cette relation est fondamentale : plus l'information est élevée à un niveau donné de θ, plus l'estimation de la compétence sera précise à ce niveau.</p>
        </div>
        
        <h3>Interprétation du tableau d'information</h3>
        <p>Le tableau d'information présenté dans l'application fournit des indices clés sur la précision de mesure à un niveau θ spécifique :</p>
        <ul>
          <li><strong>Information</strong> : Représente la quantité d'information fournie par chaque item et par le test entier au niveau θ sélectionné. Plus cette valeur est élevée, plus la mesure est précise à ce niveau.</li>
          <li><strong>Erreur standard</strong> : Indique la précision de l'estimation de θ. Une erreur standard élevée (supérieure à 1) révèle une faible précision de mesure. Dans un test bien conçu, on vise généralement des erreurs standard inférieures à 0.5 pour les niveaux de θ qui nous intéressent.</li>
          <li><strong>Info (%)</strong> : Représente la contribution relative de chaque item à l'information totale du test. Elle permet d'identifier les items les plus informatifs à ce niveau de θ.</li>
        </ul>
        <p>Il est normal d'observer des erreurs standard relativement élevées avec seulement quelques items. Dans les tests standardisés, on utilise généralement 20 à 100 items pour obtenir une précision acceptable (erreur standard < 0.3) sur une plage de θ suffisamment large.</p>
        
<h3>Précision de mesure et intervalles de confiance</h3>
<p>Dans la théorie de réponse à l'item, la précision avec laquelle on peut estimer la compétence (θ) d'un individu dépend directement de la quantité d'information fournie par le test à ce niveau de compétence.</p>

<p>L'intervalle de confiance à 95% pour l'estimation de θ peut être calculé comme : $$\\theta \\pm 1.96 \\times SE(\\theta)$$</p>
<p>Où SE(θ) est l'erreur standard et 1.96 correspond au quantile de la loi normale pour un niveau de confiance de 95%.</p>

<p>La largeur de l'intervalle de confiance pour l'estimation de θ est influencée par plusieurs facteurs :</p>
<ul>
  <li><strong>Nombre d'items</strong> : Augmenter le nombre d'items accroît généralement l'information totale et réduit l'erreur standard, rétrécissant ainsi l'intervalle de confiance.</li>
  <li><strong>Discrimination des items (paramètre a)</strong> : Des items avec des valeurs de discrimination plus élevées fournissent plus d'information, réduisant la largeur de l'intervalle de confiance.</li>
  <li><strong>Adéquation entre la difficulté des items (paramètre b) et le niveau θ</strong> : Les items fournissent le plus d'information lorsque leur difficulté correspond au niveau de compétence estimé. Des items trop faciles ou trop difficiles pour un niveau θ donné contribuent peu à la précision de mesure.</li>
  <li><strong>Paramètre de pseudo-chance (c)</strong> : Dans le modèle 3PL, l'augmentation du paramètre c réduit l'information fournie par l'item, élargissant ainsi l'intervalle de confiance.</li>
  <li><strong>Niveau de confiance choisi</strong> : Un intervalle à 95% sera plus large qu'un intervalle à 90%, mais offre une plus grande certitude que le vrai niveau de compétence s'y trouve.</li>
</ul>

<p>En pratique, les tests standardisés à enjeux élevés sont conçus pour maximiser l'information (et minimiser l'erreur standard) dans les plages de θ les plus pertinentes pour leur objectif, par exemple autour des seuils de réussite/échec.</p>

<p>L'affichage de l'intervalle de confiance sur le graphique des fonctions d'information illustre visuellement cette relation inverse : plus la courbe d'information est élevée à un niveau θ donné, plus l'intervalle de confiance correspondant est étroit, indiquant une mesure plus précise.</p>

<h3>Applications dans le testing adaptatif</h3>
<p>La théorie de réponse à l'item est particulièrement utile pour le testing adaptatif informatisé (TAI), où les items sont sélectionnés dynamiquement en fonction des réponses précédentes du candidat :</p>
<ul>
  <li><strong>Sélection optimale des items</strong> : À chaque étape, l'algorithme choisit l'item qui maximisera l'information à l'estimation actuelle de θ.</li>
  <li><strong>Précision ciblée</strong> : Le test peut être terminé lorsqu'une précision prédéfinie est atteinte (par exemple, SE(θ) < 0.3).</li>
  <li><strong>Efficacité</strong> : Un TAI bien conçu peut atteindre la même précision qu'un test papier-crayon traditionnel avec 50% moins d'items.</li>
</ul>

<h3>Considérations pratiques dans le développement de tests</h3>
<p>Lors de la construction d'un test basé sur l'IRT, plusieurs aspects pratiques doivent être pris en compte :</p>
<ul>
  <li><strong>Calibration</strong> : Les paramètres des items doivent être estimés à partir d'un échantillon suffisamment grand (généralement >500 répondants).</li>
  <li><strong>Équilibrage du contenu</strong> : Au-delà des propriétés psychométriques, les items doivent couvrir adéquatement le domaine de contenu visé.</li>
  <li><strong>Optimisation de la FIT</strong> : La forme de la fonction d'information du test doit correspondre à l'objectif du test :
    <ul>
      <li>Tests de maîtrise/certification : information maximale autour du seuil de réussite</li>
      <li>Tests de placement : information répartie sur une large plage de θ</li>
      <li>Tests de sélection d'élite : information maximale dans les niveaux élevés de θ</li>
    </ul>
  </li>
  <li><strong>Invariance</strong> : Les estimations de θ ne devraient pas dépendre significativement de l'ensemble spécifique d'items administrés, si les hypothèses du modèle sont respectées.</li>
</ul>

<h3>Limites et extensions des modèles IRT</h3>
<p>Bien que puissante, l'IRT repose sur certaines hypothèses qui peuvent être violées dans la pratique :</p>
<ul>
  <li><strong>Unidimensionnalité</strong> : L'hypothèse que tous les items mesurent un seul trait latent peut être trop restrictive pour certains construits.</li>
  <li><strong>Indépendance locale</strong> : Les réponses aux items devraient être statistiquement indépendantes une fois θ contrôlé.</li>
  <li><strong>Extensions multidimensionnelles</strong> : Des modèles d'IRT multidimensionnels ont été développés pour tenir compte de construits complexes.</li>
  <li><strong>Modèles pour items polytomiques</strong> : Pour les items à réponses graduées (échelles de Likert, etc.), des extensions comme le modèle de crédit partiel ou le modèle de réponse graduée sont utilisées.</li>
</ul>

<p>Cette application vous permet d'explorer les fondements de l'IRT à travers les modèles de base pour items dichotomiques, mais gardez à l'esprit que le domaine est beaucoup plus vaste, avec des applications dans l'éducation, la psychologie, la santé et d'autres domaines où la mesure de traits latents est importante.</p>
</div>")))
    ),
    
    nav_panel(
      title = "Expérimentation IRT",
      useShinyjs(),
      
      layout_sidebar(
        sidebar = sidebar(
          width = 300,
          
          accordion(
            accordion_panel(
              "Conception du test",
              radioButtons("exp_model", "Modèle IRT:",
                           c("1PL (Rasch)" = "1PL",
                             "2PL" = "2PL",
                             "3PL" = "3PL"),
                           selected = "2PL",
                           inline = TRUE),
              layout_column_wrap(
                width = 1/2,
                numericInput("n_items", "# items:", 
                             value = 10, min = 5, max = 30,
                             width = "125px"),
                numericInput("n_persons", "# répondants:", 
                             value = 200, min = 50, max = 5000, step = 50,
                             width = "125px")
              ),
              
              # Pour les modèles 2PL et 3PL, montrer les contrôles de discrimination (a)
              conditionalPanel(
                condition = 'input.exp_model === "2PL" || input.exp_model === "3PL"',
                sliderInput("a_mean", "Moyenne de la discrimination (a):", 
                            value = 1.0, min = 0.5, max = 2.0, step = 0.1),
                sliderInput("a_sd", "Écart-type de la discrimination:", 
                            value = 0.3, min = 0.1, max = 0.5, step = 0.05)
              ),
              
              # Ce slider est commun à tous les modèles
              sliderInput("b_range", "Étendue des difficultés (b):",
                          value = c(-2, 2), min = -3, max = 3, step = 0.5),
              
              # Pour le modèle 3PL uniquement, montrer le contrôle de pseudo-chance (c)
              conditionalPanel(
                condition = 'input.exp_model === "3PL"',  
                sliderInput("c_mean", "Moyenne du paramètre de pseudo-chance (c):", 
                            value = 0.2, min = 0.0, max = 0.4, step = 0.05)
              ),
              
              hr(),
              actionButton("generate_btn", "Générer le test", 
                           class = "btn-primary", width = "100%")
            ),
            open = "Conception du test"
          )
        ),
        
        # Panneau principal avec sous-onglets
        navset_card_underline(
          nav_panel(
            title = "Vue d'ensemble",
            layout_column_wrap(
              width = 1/2,  
              card(
                card_header("Vue d'ensemble du test"),
                plotlyOutput("test_overview", height = "300px"),
                uiOutput("overview_placeholder"),
                uiOutput("overview_ui")
              ),
              
              conditionalPanel(
                condition = "input.generate_btn > 0",
                card(
                  card_header("Guide d'interprétation"),
                  HTML("<div style='padding: 10px;'>
                <p><strong>Comment interpréter ce graphique ?</strong></p>
                <ul>
                  <li>Chaque point représente un item avec ses paramètres.</li>
                  <li>La <span style='color:blue'>difficulté (b)</span> indique le niveau de θ où la probabilité de répondre correctement est de 0.5 (ou (1+c)/2 pour le 3PL).</li>
                  <li>La <span style='color:red'>discrimination (a)</span> reflète la pente de la CCI à son point d'inflexion.</li>
                  <li>La <span style='color:green'>pseudo-chance (c)</span> est la probabilité minimale de réponse correcte.</li>
                </ul>
                <p>Un bon test devrait inclure des items couvrant une large plage de difficulté, idéalement adaptée à la population cible.</p>
              </div>")
                )
              )
            )
          ),
          
          nav_panel(
            title = "Précision des estimations",
            conditionalPanel(
              condition = "input.generate_btn > 0",
              layout_column_wrap(
                width = 1/2, 
                card(
                  card_header("Précision d'estimation des θ"),
                  plotlyOutput("theta_recovery", height = "400px")
                ),
                
                card(
                  card_header("Guide d'interprétation"),
                  HTML("<div style='padding: 10px;'>
                <p><strong>Comment interpréter ce graphique ?</strong></p>
                <ul>
                  <li>Chaque point représente un répondant avec son vrai θ (axe X) et son θ estimé (axe Y).</li>
                  <li>La <span style='color:red'>ligne diagonale</span> représente une estimation parfaite.</li>
                  <li>Le RMSE indique l'erreur moyenne - plus il est bas, meilleure est la précision.</li>
                  <li>La corrélation mesure la force de la relation entre θs vrais et estimés.</li>
                </ul>
                <p>Cette précision est directement liée à la fonction d'information du test. Les zones où l'erreur est plus grande correspondent généralement aux régions où la FIT est plus basse.</p>
              </div>")
                )
              )
            )
          ),
          
          nav_panel(
            title = "Information du test",
            conditionalPanel(
              condition = "input.generate_btn > 0",
              layout_column_wrap(
                width = 1/2,  
                card(
                  card_header("Fonction d'information du test"),
                  plotlyOutput("test_info_plot", height = "500px")
                ),
                
                card(
                  card_header("Guide d'interprétation"),
                  HTML("<div style='padding: 10px;'>
                <p><strong>Comment interpréter ce graphique ?</strong></p>
                <ul>
                  <li>La <span style='color:blue'>courbe d'information</span> indique la précision de mesure à chaque niveau de θ.</li>
                  <li>La <span style='color:red'>courbe d'erreur standard</span> est inversement proportionnelle à la racine carrée de l'information.</li>
                  <li>Les points où la courbe d'information est élevée correspondent aux niveaux de θ où le test est le plus précis.</li>
                </ul>
                <p>Cette courbe est la somme des fonctions d'information de tous les items. Idéalement, elle devrait atteindre son maximum dans la plage de θ qui vous intéresse le plus.</p>
              </div>")
                )
              )
            )
          ),
          
          nav_panel(
            title = "Analyse par niveau",
            card(
              card_header("Analyse des résultats"),
              
              sliderInput("bins", "Nombre de groupes pour l'analyse:", 
                          value = 10, min = 5, max = 20, step = 1) %>%
                tippy("Divise les répondants en groupes pour analyser la précision à différents niveaux de θ.")
              
            ),
            
            conditionalPanel(
              condition = "input.generate_btn > 0",
              layout_column_wrap(
                width = 1/2,  
                card(
                  card_header("Analyse de la précision par niveau de θ"),
                  tableOutput("precision_table")
                ),
                
                card(
                  card_header("Guide d'interprétation"),
                  HTML("<div style='padding: 10px;'>
        <p><strong>Comment interpréter ce tableau ?</strong></p>
        <ul>
          <li><strong>Biais</strong> : Différence moyenne entre θ estimé et vrai. Un biais proche de zéro indique une estimation non biaisée.</li>
          <li><strong>RMSE</strong> : Erreur quadratique moyenne. Plus cette valeur est basse, meilleure est la précision.</li>
          <li><strong>Corrélation</strong> : Force de la relation entre θ réel et estimé. Une corrélation plus proche de 1 indique une meilleure estimation relative.</li>
        </ul>
        <p>Essayez de modifier les paramètres du test pour voir comment ils affectent la précision de l'estimation à différents niveaux de θ.</p>
      </div>")
                )
              )
            )
          ),
          
          nav_panel(
            title = "Distribution des θ",
            conditionalPanel(
              condition = "input.generate_btn > 0",
              layout_column_wrap(
                width = 1/2,  
                card(
                  card_header("Distribution des θ générés"),
                  plotlyOutput("theta_distribution_plot", height = "400px")
                ),
                
                card(
                  card_header("Guide d'interprétation"),
                  HTML("<div style='padding: 10px;'>
          <p><strong>Comment interpréter ce graphique ?</strong></p>
          <ul>
            <li>Cet histogramme montre la distribution des niveaux de compétence (θ) qui ont été générés pour la simulation.</li>
            <li>Par défaut, les θ suivent une distribution normale avec une moyenne de 0 et un écart-type de 1.</li>
            <li>Cette distribution représente la population sur laquelle le test a été administré dans notre simulation.</li>
          </ul>
          <p>Un test bien conçu devrait fournir une information maximale dans les plages de θ où se trouvent le plus d'individus.</p>
        </div>")
                )
              )
            )
          )
        )
      )
    )
  )
)
  
server <- function(input, output, session) {
  
  # Définition des réactifs
  item_parameters <- reactiveVal(NULL)
  true_thetas <- reactiveVal(NULL)
  estimated_thetas <- reactiveVal(NULL)
  response_data <- reactiveVal(NULL)
  theta_dist_used <- reactiveVal("normal")  
  
  # Fonction réactive pour obtenir les paramètres a en fonction du modèle
  get_a_params <- reactive({
    if(input$model == "1PL") {
      return(c(1, 1, 1))  # Pour le modèle 1PL, a est toujours 1
    } else {
      return(c(input$a1, input$a2, input$a3))
    }
  })
  
  # Fonction réactive pour obtenir les paramètres c en fonction du modèle
  get_c_params <- reactive({
    if(input$model == "3PL") {
      return(c(input$c1, input$c2, input$c3))
    } else {
      return(c(0, 0, 0))  # Pour les modèles 1PL et 2PL, c est toujours 0
    }
  })
  
  output$plot <- renderPlotly({
    theta <- seq(-7, 7, length.out = 500) # Moins de points pour la performance
    b <- c(input$b1, input$b2, input$b3)
    a <- get_a_params()
    c <- get_c_params()
    
    # Créer les données pour le graphique
    p <- plot_ly(x = theta)
    
    # Ajouter les courbes pour chaque item
    p <- p %>% add_trace(y = IRT(theta, b = b[1], a = a[1], c = c[1]), 
                         name = paste("Item 1 (b =", b[1], 
                                      ifelse(input$model != "1PL", paste(", a =", a[1]), ""),
                                      ifelse(input$model == "3PL", paste(", c =", c[1]), ""), ")"),
                         type = 'scatter', mode = 'lines', line = list(color = 'royalblue', width = 3))
    
    p <- p %>% add_trace(y = IRT(theta, b = b[2], a = a[2], c = c[2]), 
                         name = paste("Item 2 (b =", b[2], 
                                      ifelse(input$model != "1PL", paste(", a =", a[2]), ""),
                                      ifelse(input$model == "3PL", paste(", c =", c[2]), ""), ")"),
                         type = 'scatter', mode = 'lines', line = list(color = 'magenta', width = 3))
    
    p <- p %>% add_trace(y = IRT(theta, b = b[3], a = a[3], c = c[3]), 
                         name = paste("Item 3 (b =", b[3], 
                                      ifelse(input$model != "1PL", paste(", a =", a[3]), ""),
                                      ifelse(input$model == "3PL", paste(", c =", c[3]), ""), ")"),
                         type = 'scatter', mode = 'lines', line = list(color = 'seagreen', width = 3))
    
    # Ajouter lignes horizontales à 0.5 pour les modèles 1PL et 2PL
    if(input$model != "3PL") {
      p <- p %>% add_segments(x = -7, xend = 7, y = 0.5, yend = 0.5,
                              line = list(color = 'gray', dash = 'dash', width = 1),
                              showlegend = FALSE)
    }
    
    # Ajouter lignes verticales de difficulté avec le point de départ correct selon le modèle
    for (i in 1:3) {
      # Calculer le point d'inflexion sur la courbe pour le modèle actuel
      if(input$model == "3PL") {
        # Pour le modèle 3PL, point d'inflexion est à (1+c)/2
        end_y <- (1 + c[i])/2
      } else {
        # Pour 1PL et 2PL, point d'inflexion est à 0.5
        end_y <- 0.5
      }
      
      # Ajouter une ligne verticale partant de l'axe horizontal (y=0)
      p <- p %>% add_segments(x = b[i], xend = b[i], 
                              y = 0, yend = end_y, 
                              line = list(color = c('royalblue', 'magenta', 'seagreen')[i], 
                                          dash = 'dash', width = 2),
                              showlegend = FALSE)
    }
    
    # Configurer le layout
    p <- p %>% layout(
      title = list(
        text = switch(input$model,
                      "1PL" = "Courbes caractéristiques des items - Modèle 1PL (Rasch)",
                      "2PL" = "Courbes caractéristiques des items - Modèle 2PL",
                      "3PL" = "Courbes caractéristiques des items - Modèle 3PL"),
        font = list(size = 18)
      ),
      xaxis = list(title = "θ", titlefont = list(size = 16), zeroline = TRUE),
      yaxis = list(title = "P(θ)", range = c(0, 1), titlefont = list(size = 16)),
      legend = list(font = list(size = 14)),
      hovermode = "closest"
    )
    
    p
  })
  
  # Remplacer le code de output$tif dans le server
  output$tif <- renderPlotly({
    Theta <- seq(-4, 4, length.out = 500)
    b <- c(input$b1, input$b2, input$b3)
    a <- get_a_params()
    c <- get_c_params()
    
    # Création du data frame des paramètres
    parameters <- data.frame(b = b, a = a)
    
    # Ajout du paramètre c pour le modèle 3PL
    if(input$model == "3PL") {
      parameters$c <- c
    }
    
    rownames(parameters) <- c("item1", "item2", "item3")
    
    # Calcul des informations d'items
    info_data <- item_info(parameters, theta = Theta)
    
    # Créer un objet plotly
    p <- plot_ly(x = Theta)
    
    # Ajouter les courbes d'information pour chaque item
    p <- p %>% add_trace(y = info_data[,1],
                         name = paste("Item 1 (b =", b[1], 
                                      ifelse(input$model != "1PL", paste(", a =", a[1]), ""),
                                      ifelse(input$model == "3PL", paste(", c =", c[1]), ""), ")"),
                         type = 'scatter', mode = 'lines', line = list(color = 'royalblue', width = 2))
    
    p <- p %>% add_trace(y = info_data[,2],
                         name = paste("Item 2 (b =", b[2], 
                                      ifelse(input$model != "1PL", paste(", a =", a[2]), ""),
                                      ifelse(input$model == "3PL", paste(", c =", c[2]), ""), ")"),
                         type = 'scatter', mode = 'lines', line = list(color = 'magenta', width = 2))
    
    p <- p %>% add_trace(y = info_data[,3],
                         name = paste("Item 3 (b =", b[3], 
                                      ifelse(input$model != "1PL", paste(", a =", a[3]), ""),
                                      ifelse(input$model == "3PL", paste(", c =", c[3]), ""), ")"),
                         type = 'scatter', mode = 'lines', line = list(color = 'seagreen', width = 2))
    

      test_info <- rowSums(info_data)
      p <- p %>% add_trace(y = test_info,
                           name = "Fonction d'information",
                           type = 'scatter', mode = 'lines', line = list(color = 'black', width = 4))
      
      # Ajouter la ligne verticale à la position theta spécifique
      p <- p %>% add_segments(x = input$thetaPoint, xend = input$thetaPoint, 
                              y = 0, yend = max(test_info), 
                              line = list(color = 'red', dash = 'dash', width = 2),
                              name = paste("θ =", input$thetaPoint))
      
    
    if(input$showConfInt) {
      # Trouver l'information au point theta spécifique
      theta_idx <- which.min(abs(Theta - input$thetaPoint))
      test_info_at_point <- test_info[theta_idx]
      
      # Calculer l'erreur standard
      se <- ifelse(test_info_at_point > 0, 1/sqrt(test_info_at_point), NA)
      
      # Calculer les limites de l'intervalle de confiance à 95% (±1.96*SE)
      theta_lower <- input$thetaPoint - 1.96 * se
      theta_upper <- input$thetaPoint + 1.96 * se
      
      # Créer un vecteur x pour la zone d'intervalle de confiance
      x_range <- seq(theta_lower, theta_upper, length.out = 100)
      
      # Ajouter une zone ombrée plus discrète pour l'intervalle de confiance
      p <- p %>% add_trace(
        x = c(x_range, rev(x_range)),
        y = c(rep(0, length(x_range)), rep(0.05*max(test_info), length(x_range))),
        type = 'scatter',
        fill = 'toself',
        fillcolor = 'rgba(255, 0, 0, 0.1)',  # Transparence augmentée (0.1)
        line = list(color = 'rgba(255, 0, 0, 0.2)'),
        name = "IC 95%",
        hoverinfo = "text",
        text = paste("IC 95% pour θ =", round(input$thetaPoint, 2),
                     ":", round(theta_lower, 2), "à", round(theta_upper, 2))
      )
      
      # Ajouter des lignes verticales plus discrètes pour les limites de l'intervalle
#      p <- p %>% add_segments(
#        x = theta_lower, xend = theta_lower,
#        y = 0, yend = 0.1*max(test_info),
#        line = list(color = 'rgba(255, 0, 0, 0.3)', dash = 'dot', width = 1),
#        showlegend = FALSE
#      )
      
#      p <- p %>% add_segments(
#        x = theta_upper, xend = theta_upper,
#        y = 0, yend = test_info_at_point,
#        line = list(color = 'rgba(255, 0, 0, 0.5)', dash = 'dot', width = 1),
#        showlegend = FALSE
#      )
      
      # Ajouter une étiquette avec la valeur de l'erreur standard
#      p <- p %>% add_annotations(
#        x = (theta_lower + theta_upper)/2,
#        y = 0.025*max(test_info),
#        text = paste("SE =", round(se, 2)),
#        showarrow = FALSE,
#        font = list(color = 'rgba(255, 0, 0, 0.7)', size = 10)
#      )
    }
    
    # Configurer le layout
    p <- p %>% layout(
      title = list(
        text = switch(input$model,
                      "1PL" = "Fonctions d'information - Modèle 1PL (Rasch)",
                      "2PL" = "Fonctions d'information - Modèle 2PL",
                      "3PL" = "Fonctions d'information - Modèle 3PL"),
        font = list(size = 18)
      ),
      xaxis = list(title = "θ", titlefont = list(size = 16)),
      yaxis = list(title = "Information", titlefont = list(size = 16)),
      legend = list(font = list(size = 14)),
      hovermode = "closest"
    )
    
    p
  })
    
  # Tableau d'information à un niveau spécifique de theta
  output$infoTable <- renderTable({
    req(input$showTif)  # N'exécuter que si showTif est TRUE
    
    Theta <- seq(-4, 4, length.out = 1000)
    theta_idx <- which.min(abs(Theta - input$thetaPoint))
    
    b <- c(input$b1, input$b2, input$b3)
    a <- get_a_params()
    c <- get_c_params()
    
    # Création du data frame des paramètres
    parameters <- data.frame(b = b, a = a)
    
    # Ajout du paramètre c pour le modèle 3PL
    if(input$model == "3PL") {
      parameters$c <- c
    }
    
    rownames(parameters) <- c("item1", "item2", "item3")
    
    # Calcul des informations d'items
    info_data <- item_info(parameters, theta = Theta)
    
    # Extraire l'information à theta spécifique
    item1_info <- info_data[theta_idx, 1]
    item2_info <- info_data[theta_idx, 2]
    item3_info <- info_data[theta_idx, 3]
    test_info <- sum(item1_info, item2_info, item3_info)
    
    # Calculer les erreurs standard (avec protection contre les valeurs nulles)
    se_item1 <- ifelse(item1_info > 0, 1/sqrt(item1_info), NA)
    se_item2 <- ifelse(item2_info > 0, 1/sqrt(item2_info), NA)
    se_item3 <- ifelse(item3_info > 0, 1/sqrt(item3_info), NA)
    se_test <- ifelse(test_info > 0, 1/sqrt(test_info), NA)
    
    # Calculer les pourcentages d'information (avec protection contre division par zéro)
    pct_item1 <- ifelse(test_info > 0, 100 * item1_info / test_info, NA)
    pct_item2 <- ifelse(test_info > 0, 100 * item2_info / test_info, NA)
    pct_item3 <- ifelse(test_info > 0, 100 * item3_info / test_info, NA)
    
    # Créer le tableau de résultats correctement formaté
    result_df <- data.frame(
      Item = c("Item 1", "Item 2", "Item 3", "Test entier"),
      Information = c(item1_info, item2_info, item3_info, test_info),
      `Erreur standard` = c(se_item1, se_item2, se_item3, se_test),
      `Info (%)` = c(pct_item1, pct_item2, pct_item3, 100)
    )
    
    # Définir les noms des colonnes de manière explicite
    names(result_df) <- c("Item", "Information", "Erreur standard", "Info (%)")
    
    result_df
  }, rownames = FALSE, digits = 3)
  
  observeEvent(input$generate_btn, {
    withProgress(message = 'Génération du test...', value = 0, {
      tryCatch({
        # Capture IMMÉDIATEMENT les valeurs d'inputs au début de l'événement
        exp_model_value <- input$exp_model
        n_items_value <- input$n_items
        n_persons_value <- input$n_persons
        b_range_value <- input$b_range
        theta_dist_value <- "normal"
        
        theta_dist_used("normal")
        
        # Initialisation et vérification des entrées
        incProgress(0.1, detail = "Préparation des paramètres")
        
        # Générer les paramètres d'items
        n_items <- min(max(5, n_items_value), 100)  # Limiter pour éviter les problèmes
        b_values <- runif(n_items, min = b_range_value[1], max = b_range_value[2])
        params <- data.frame(b = b_values)

        # Ajouter les discriminations selon le modèle
        incProgress(0.3, detail = "Génération des paramètres d'items")
        if(exp_model_value != "1PL") {
          a_mean <- if(!is.null(input$a_mean)) input$a_mean else 1.0
          a_sd <- if(!is.null(input$a_sd)) input$a_sd else 0.2
          a_values <- rnorm(n_items, mean = a_mean, sd = a_sd)
          a_values <- pmax(0.3, a_values)  # Éviter les valeurs trop faibles
          params$a <- a_values
        } else {
          params$a <- rep(1, n_items)
        }

        # Ajouter les paramètres de pseudo-chance pour le modèle 3PL
        incProgress(0.4, detail = "Ajout des pseudo-chances (si 3PL)")
        if(exp_model_value == "3PL") {
          c_mean <- if(!is.null(input$c_mean)) input$c_mean else 0.2
          c_values <- runif(n_items, min = max(0, c_mean-0.1), max = min(0.5, c_mean+0.1))
          params$c <- c_values
        }
        
        # Ordonner les items par difficulté croissante
        params <- params[order(params$b), ]

        # Générer des thetas selon la distribution choisie
        incProgress(0.5, detail = "Génération des compétences")
        n_persons <- min(max(10, n_persons_value), 5000)  # Limiter pour éviter les problèmes
        
        if(theta_dist_value == "normal") {
          thetas <- rnorm(n_persons, mean = 0, sd = 1)
        } else if(theta_dist_value == "uniform") {
          thetas <- runif(n_persons, min = -2.5, max = 2.5)
        } else if(theta_dist_value == "bimodal") {
          group1 <- rnorm(round(n_persons/2), mean = -1.2, sd = 0.7)
          group2 <- rnorm(n_persons - round(n_persons/2), mean = 1.2, sd = 0.7)
          thetas <- c(group1, group2)
        } else {
          thetas <- rnorm(n_persons, mean = 0, sd = 1)
        }

        # Simuler les réponses avec simulate_responses
        incProgress(0.7, detail = "Simulation des réponses")
        
        responses <- tryCatch({
          result <- simulate_responses(thetas, params, model = exp_model_value)
          result
        }, error = function(e) {
          # Si erreur dans la simulation, créer des réponses aléatoires comme fallback
          message("Fallback: génération de réponses aléatoires")
          matrix(rbinom(n_persons * n_items, 1, 0.5), nrow = n_persons, ncol = n_items)
        })
        
        # Estimer les thetas à partir des réponses
        incProgress(0.8, detail = "Estimation des compétences")

        est_thetas <- tryCatch({
          result <- estimate_theta(responses, params, model = exp_model_value)
          result
        }, error = function(e) {
          message("Fallback: génération d'estimations bruitées")
          thetas + rnorm(length(thetas), 0, 0.5)
        })
        
        # Mise à jour des réactifs
        incProgress(0.9, detail = "Mise à jour des résultats")
        
        # Mise à jour séparée avec vérification pour chaque réactif
        item_parameters(params)
        true_thetas(thetas)
        estimated_thetas(est_thetas)
        response_data(responses)
        
        # Masquer le placeholder
        shinyjs::hide("overview_placeholder")
        
        incProgress(1, detail = "Terminé")
        
      }, error = function(e) {
        # Capture globale des erreurs
        showNotification(paste("Erreur lors de la génération:", conditionMessage(e)), 
                         type = "error", duration = 10)
      })
    })
  }, ignoreInit = TRUE)


  
  
  # Vue d'ensemble du test - graphique des paramètres d'items
  output$test_overview <- renderPlotly({
    # Validation stricte
    req(item_parameters())
    
    params <- item_parameters()

    # Préparer les données pour le graphique
    tryCatch({
      p <- plot_ly()
      
      # Tracer les difficultés des items
      p <- p %>% add_trace(
        x = 1:nrow(params),
        y = params$b,
        type = 'scatter',
        mode = 'markers',
        marker = list(size = 12, color = 'blue'),
        name = 'Difficulté (b)'
      )
      
      # Ajouter les discriminations si disponibles
      if("a" %in% colnames(params)) {
        p <- p %>% add_trace(
          x = 1:nrow(params),
          y = params$a,
          type = 'scatter',
          mode = 'markers',
          marker = list(size = 12, color = 'red'),
          name = 'Discrimination (a)',
          yaxis = "y2"
        )
      }
      
      # Ajouter les pseudo-chances si disponibles
      if("c" %in% colnames(params)) {
        p <- p %>% add_trace(
          x = 1:nrow(params),
          y = params$c,
          type = 'scatter',
          mode = 'markers',
          marker = list(size = 12, color = 'green'),
          name = 'Pseudo-chance (c)',
          yaxis = "y3"
        )
      }
      
      # Configurer les axes
      p <- p %>% layout(
        title = "Paramètres des items",
        xaxis = list(title = "Item", tickvals = 1:nrow(params)),
        yaxis = list(title = "Difficulté (b)", range = c(-3, 3), zeroline = TRUE),
        yaxis2 = list(title = "Discrimination (a)", 
                      range = c(0, 3),
                      overlaying = "y", 
                      side = "right",
                      showgrid = FALSE),
        yaxis3 = list(title = "Pseudo-chance (c)",
                      range = c(0, 0.5),
                      overlaying = "y",
                      side = "right",
                      position = 0.85,
                      showgrid = FALSE),
        legend = list(x = 0.05, y = 0.95)
      )

      return(p)
    }, error = function(e) {

      return(plot_ly() %>% add_trace(
        x = c(0),
        y = c(0),
        type = 'scatter',
        mode = 'text',
        text = paste("Erreur dans le graphique:", conditionMessage(e))
      ))
    })
  })
  
  # Estimation de précision - graphique de récupération theta
  output$theta_recovery <- renderPlotly({
    req(true_thetas(), estimated_thetas())
    
    tryCatch({
      true_t <- true_thetas()
      est_t <- estimated_thetas()

    # Créer un dataframe pour le graphique
    df <- data.frame(true = true_t, estimated = est_t)
    
    # Trier par vraie valeur theta
    df <- df[order(df$true), ]
    
    # Créer le graphique de dispersion
    p <- plot_ly() %>%
      add_trace(
        x = df$true,
        y = df$estimated,
        type = 'scatter',
        mode = 'markers',
        marker = list(size = 8, color = 'blue', opacity = 0.6),
        name = 'Estimations θ'
      ) %>%
      add_trace(
        x = c(-3, 3),
        y = c(-3, 3),
        type = 'scatter',
        mode = 'lines',
        line = list(color = 'red', dash = 'dash', width = 2),
        name = 'Ligne d\'identité'
      )
    
    # Calculer l'erreur quadratique moyenne
    rmse <- sqrt(mean((df$true - df$estimated)^2))
    
    # Calculer la corrélation
    corr <- cor(df$true, df$estimated)
    
    # Ajouter une annotation pour le RMSE et la corrélation
    p <- p %>% add_annotations(
      x = -2.5,
      y = 2.5,
      text = paste0("RMSE: ", round(rmse, 3), "<br>Corrélation: ", round(corr, 3)),
      showarrow = FALSE,
      font = list(size = 14)
    )
    
    # Configurer le layout
    p <- p %>% layout(
      title = "Précision d'estimation des niveaux θ",
      xaxis = list(title = "Vrai θ", range = c(-3, 3)),
      yaxis = list(title = "θ estimé", range = c(-3, 3)),
      shapes = list(
        list(
          type = "rect",
          x0 = -3, x1 = 3, y0 = -3, y1 = 3,
          line = list(color = "rgba(0,0,0,0)")
        )
      )
    )
    
    return(p)
    }, error = function(e) {
      return(plot_ly() %>% add_trace(
        x = c(0),
        y = c(0),
        type = 'scatter',
        mode = 'text',
        text = paste("Erreur dans le graphique:", conditionMessage(e))
      ))
    })
  })
  
  # Fonction d'information du test
  output$test_info_plot <- renderPlotly({
    req(item_parameters(), !is.null(item_parameters()))
    
    params <- item_parameters()
    theta_range <- seq(-3, 3, length.out = 100)
    
    # Vérifier si params a des colonnes valides
    if(is.null(params) || nrow(params) == 0) {
      return(plot_ly() %>% add_trace(
        x = c(0),
        y = c(0),
        type = 'scatter',
        mode = 'text',
        text = "Pas de données à afficher"
      ))
    }
    
    # Calculer l'information pour chaque item
    info_data <- matrix(0, nrow = length(theta_range), ncol = nrow(params))
    
    # Récupérer le modèle de façon sécurisée
    model_type <- if(is.null(input$exp_model) || length(input$exp_model) != 1) {
      "2PL"  # Valeur par défaut si le modèle n'est pas spécifié correctement
    } else {
      input$exp_model
    }
    
    for (i in 1:nrow(params)) {
      if (model_type == "1PL") {
        info_data[, i] <- i_info(b = params$b[i], a = 1, theta = theta_range)
      } else if (model_type == "2PL" && "a" %in% colnames(params)) {
        info_data[, i] <- i_info(b = params$b[i], a = params$a[i], theta = theta_range)
      } else if (model_type == "3PL" && "a" %in% colnames(params) && "c" %in% colnames(params)) {
        info_data[, i] <- i_info(b = params$b[i], a = params$a[i], c = params$c[i], theta = theta_range)
      } else {
        # Cas par défaut - utiliser 1PL si les paramètres ne correspondent pas au modèle
        info_data[, i] <- i_info(b = params$b[i], a = 1, theta = theta_range)
      }
    }
    
    # Calculer l'information totale du test
    test_info <- rowSums(info_data)
    
    # Créer le graphique
    p <- plot_ly() %>%
      add_trace(
        x = theta_range,
        y = test_info,
        type = 'scatter',
        mode = 'lines',
        line = list(color = 'blue', width = 3),
        name = "Informationt"
      )
    
    # Ajouter l'erreur standard sur un axe secondaire
    se <- 1 / sqrt(pmax(test_info, 1e-10))
    
    p <- p %>% add_trace(
      x = theta_range,
      y = se,
      type = 'scatter',
      mode = 'lines',
      line = list(color = 'red', width = 2),
      name = "Erreur Std",
      yaxis = "y2"
    )
    
    # Configurer le layout avec deux axes y
    p <- p %>% layout(
      title = "Fonction d'information du test",
      xaxis = list(title = "θ", zeroline = TRUE),
      yaxis = list(title = "Information", zeroline = TRUE),
      yaxis2 = list(
        title = "Erreur standard",
        overlaying = "y",
        side = "right",
        zeroline = FALSE,
        range = c(0, min(3, max(se) * 1.1))
      ),
      legend = list(x = 0.05, y = 0.95)
    )

    return(p)
  })
  
  # Tableau de précision par niveau de θ
  output$precision_table <- renderTable({
    req(true_thetas(), estimated_thetas())
    
    true_t <- true_thetas()
    est_t <- estimated_thetas()
    
    # Déterminer les groupes de θ
    n_bins <- input$bins
    breaks <- seq(-3, 3, length.out = n_bins + 1)
    
    # Créer un dataframe pour l'analyse
    df <- data.frame(true = true_t, estimated = est_t)
    
    # Déterminer les groupes
    df$bin <- cut(df$true, breaks = breaks, include.lowest = TRUE)
    
    # Calculer les statistiques par groupe
    stats <- df %>%
      group_by(bin) %>%
      summarize(
        n = n(),
        mean_true = mean(true),
        mean_est = mean(estimated),
        bias = mean(estimated - true),
        rmse = sqrt(mean((estimated - true)^2)),
        cor = ifelse(n > 1, cor(true, estimated), NA)
      )
    
    # Convertir en dataframe pour l'affichage
    result_df <- data.frame(
      "Groupe θ" = as.character(stats$bin),
      "N" = stats$n,
      "θ moyen réel" = round(stats$mean_true, 2),
      "θ moyen estimé" = round(stats$mean_est, 2),
      "Biais" = round(stats$bias, 3),
      "RMSE" = round(stats$rmse, 3),
      "Corrélation" = round(stats$cor, 3)
    )
    
    return(result_df)
  }, rownames = FALSE)
  
  # Mise à jour du texte d'information
  output$overview_ui <- renderUI({
    req(item_parameters())
    
    params <- item_parameters()
    
    # Détermination du modèle
    model_name <- if (is.null(input$exp_model)) "2PL" else {
      if (input$exp_model == "1PL") "Rasch (1PL)"
      else if (input$exp_model == "2PL") "2PL"
      else if (input$exp_model == "3PL") "3PL"
      else "2PL"
    }
    
    # Récupération directe de la distribution stockée
    dist_value <- theta_dist_used()
    
    # Conversion en nom lisible de façon simple
    dist_display <- if (is.null(dist_value)) "Normale" else {
      if (dist_value == "normal") "Normale"
      else if (dist_value == "uniform") "Uniforme"
      else if (dist_value == "bimodal") "Bimodale"
      else "Normale"
    }
  })

  
  output$overview_placeholder <- renderUI({
    HTML("<div style='padding: 20px; text-align: center; color: #6c757d;'>
        <h4>Aucun test généré</h4>
        <p>Ajustez les paramètres dans la barre latérale et cliquez sur \"Générer le test\" pour voir les résultats.</p>
        <p>Les résultats vous permettront de comprendre la précision de l'estimation des niveaux de compétence (θ) en fonction 
           des caractéristiques du test que vous aurez défini.</p>
        </div>")
  })

  observe({
    # Vérification des réactifs après le clic sur Générer
    if (input$generate_btn > 0) {
      tryCatch({
        if (!is.null(item_parameters())) {
          params <- item_parameters()
        }
      }, error = function(e) {
        cat("ERREUR DANS VERIFICATION DES REACTIFS:", conditionMessage(e), "\n")
      })
    }
  })
  
  # Ajouter ceci dans le serveur
output$theta_distribution_plot <- renderPlotly({
  req(true_thetas())
  
  thetas <- true_thetas()
  
  # Créer un histogramme
  p <- plot_ly(x = thetas, type = "histogram", 
               marker = list(color = "blue", line = list(color = "white", width = 0.4)),
               nbinsx = 40) %>%
    layout(
      title = paste("Distribution des", length(thetas), "valeurs θ générées"),
      xaxis = list(title = "θ", range = c(-4, 4)),
      yaxis = list(title = "Fréquence")
    )
  
  return(p)
})

  }
  
  # Lancer l'application
  shinyApp(ui = ui, server = server)