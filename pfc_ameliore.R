# =============================================================================
# PROBLÈME DE FLOTTE ET DE CAHIER DES CHARGES (PFC)
# Algorithme de Clarke & Wright avec clustering K-means
# =============================================================================

# --- Chargement des packages --------------------------------------------------
library(readxl)
library(ggplot2)

# --- Paramètres globaux -------------------------------------------------------
CAPACITE_VEHICULE <- 70
COUT_PAR_VEHICULE <- 1000

# --- Chargement des données ---------------------------------------------------
# Chemins vers les fichiers Excel (modifie si nécessaire)
chemin_clients <- "C:/Users/Lenovo/Desktop/PFE/archive (2)/client.xlsx"
chemin_depots  <- "C:/Users/Lenovo/Desktop/PFE/archive (2)/Classeur_depot.xlsx"

if (!file.exists(chemin_clients)) stop(paste("Fichier introuvable :", chemin_clients))
if (!file.exists(chemin_depots))  stop(paste("Fichier introuvable :", chemin_depots))

clients <- read_excel(chemin_clients)
depots  <- read_excel(chemin_depots)

num_clients <- nrow(clients)
num_depots  <- nrow(depots)

cat(sprintf("Données chargées : %d clients, %d dépôts\n", num_clients, num_depots))

# --- Fonction : distance de Haversine (km) ------------------------------------
haversine <- function(lat1, lon1, lat2, lon2) {
  R    <- 6371
  phi1 <- lat1 * pi / 180
  phi2 <- lat2 * pi / 180
  dphi <- (lat2 - lat1) * pi / 180
  dlam <- (lon2 - lon1) * pi / 180
  a    <- sin(dphi / 2)^2 + cos(phi1) * cos(phi2) * sin(dlam / 2)^2
  return(2 * R * atan2(sqrt(a), sqrt(1 - a)))
}

# --- Clustering K-means -------------------------------------------------------
set.seed(42)
clustering       <- kmeans(
  clients[, c("longitude", "latitude")],
  centers  = as.matrix(depots[, c("longitude", "latitude")]),
  nstart   = 1,
  iter.max = 100
)
clients$groupe   <- clustering$cluster          # entier  -> comparaisons
clients$groupe_f <- as.factor(clustering$cluster) # facteur -> ggplot

# Résumé demande par groupe
demande_par_depot <- aggregate(demande ~ groupe, data = clients, FUN = sum)
demande_par_depot$nb_voitures <- ceiling(demande_par_depot$demande / CAPACITE_VEHICULE)
cat("\n--- Demande et véhicules estimés par dépôt ---\n")
print(demande_par_depot)

# --- Visualisation ------------------------------------------------------------
graph <- ggplot(clients, aes(x = longitude, y = latitude, color = groupe_f)) +
  geom_point(size = 3, alpha = 0.8) +
  geom_text(aes(label = clientID), vjust = -1, size = 2.8, show.legend = FALSE) +
  geom_point(data = depots, aes(x = longitude, y = latitude),
             color = "black", size = 5, shape = 17, inherit.aes = FALSE) +
  geom_text(data = depots,
            aes(x = longitude, y = latitude, label = paste("Dépôt", seq_len(nrow(depots)))),
            vjust = 2, size = 3, color = "black", inherit.aes = FALSE) +
  scale_color_brewer(palette = "Set1", name = "Groupe (dépôt)") +
  labs(
    title    = "Localisation des clients — Clustering K-means",
    subtitle = sprintf("%d clients, %d dépôts, capacité = %d", num_clients, num_depots, CAPACITE_VEHICULE),
    x = "Longitude", y = "Latitude"
  ) +
  theme_minimal(base_size = 13)
print(graph)

# --- Matrices de distances ----------------------------------------------------
# Client <-> Dépôt  [num_clients × num_depots]
distances_cd <- matrix(0, nrow = num_clients, ncol = num_depots)
for (i in seq_len(num_clients)) {
  for (j in seq_len(num_depots)) {
    distances_cd[i, j] <- haversine(
      clients$latitude[i], clients$longitude[i],
      depots$latitude[j],  depots$longitude[j]
    )
  }
}

# Client <-> Client  [num_clients × num_clients]
distances_cc <- matrix(0, nrow = num_clients, ncol = num_clients)
for (i in seq_len(num_clients)) {
  for (j in seq_len(num_clients)) {
    distances_cc[i, j] <- haversine(
      clients$latitude[i], clients$longitude[i],
      clients$latitude[j], clients$longitude[j]
    )
  }
}

# --- Algorithme de Clarke & Wright --------------------------------------------
# Initialisation explicite AVANT la boucle
total_price    <- 0
total_voitures <- 0
resultats      <- list()

for (groupe_id in seq_len(num_depots)) {
  
  cat(sprintf("\n========== GROUPE %d (Dépôt %d) ==========\n", groupe_id, groupe_id))
  
  idx_groupe <- which(clients$groupe == groupe_id)
  
  if (length(idx_groupe) == 0) {
    cat("  Aucun client dans ce groupe.\n")
    next
  }
  
  # Calcul des économies de Clarke & Wright
  economies <- data.frame(economie = numeric(), client_i = integer(), client_j = integer())
  
  for (i in idx_groupe) {
    for (j in idx_groupe) {
      if (i >= j) next
      eco <- distances_cd[i, groupe_id] + distances_cd[j, groupe_id] - distances_cc[i, j]
      if (eco > 0) {
        economies <- rbind(economies, data.frame(economie = eco, client_i = i, client_j = j))
      }
    }
  }
  
  # Construction de la tournée
  if (nrow(economies) > 0) {
    economies       <- economies[order(economies$economie, decreasing = TRUE), ]
    clients_visites <- unique(c(economies$client_i, economies$client_j))
  } else {
    clients_visites <- c()
  }
  
  tournee <- c(clients_visites, setdiff(idx_groupe, clients_visites))
  
  if (length(tournee) == 0) {
    cat("  Aucun client à traiter.\n")
    next
  }
  
  demands <- clients$demande[tournee]
  cat(sprintf("  %d clients | Demande totale : %d\n", length(tournee), sum(demands)))
  
  # Découpage en routes (respect de la capacité)
  routes          <- list()
  route_courante  <- c()
  cap_courante    <- 0
  prix_route      <- distances_cd[tournee[1], groupe_id]
  nb_voitures_grp <- 0
  
  for (k in seq_along(tournee)) {
    client_k  <- tournee[k]
    demande_k <- demands[k]
    
    if (cap_courante + demande_k > CAPACITE_VEHICULE && length(route_courante) > 0) {
      # Fermer route courante
      dernier         <- route_courante[length(route_courante)]
      prix_route      <- prix_route + distances_cd[dernier, groupe_id]
      nb_voitures_grp <- nb_voitures_grp + 1
      routes[[nb_voitures_grp]] <- list(
        clients = route_courante, charge = cap_courante, prix_km = round(prix_route, 2)
      )
      cat(sprintf("  Véhicule %d : [%s] | Charge : %d | Distance : %.2f km\n",
                  nb_voitures_grp,
                  paste(clients$clientID[route_courante], collapse = " -> "),
                  cap_courante, prix_route))
      # Nouvelle route
      route_courante <- c()
      cap_courante   <- 0
      prix_route     <- distances_cd[client_k, groupe_id]
    }
    
    if (length(route_courante) > 0) {
      prix_route <- prix_route + distances_cc[route_courante[length(route_courante)], client_k]
    }
    route_courante <- c(route_courante, client_k)
    cap_courante   <- cap_courante + demande_k
  }
  
  # Fermer la dernière route
  if (length(route_courante) > 0) {
    dernier         <- route_courante[length(route_courante)]
    prix_route      <- prix_route + distances_cd[dernier, groupe_id]
    nb_voitures_grp <- nb_voitures_grp + 1
    routes[[nb_voitures_grp]] <- list(
      clients = route_courante, charge = cap_courante, prix_km = round(prix_route, 2)
    )
    cat(sprintf("  Véhicule %d : [%s] | Charge : %d | Distance : %.2f km\n",
                nb_voitures_grp,
                paste(clients$clientID[route_courante], collapse = " -> "),
                cap_courante, prix_route))
  }
  
  cout_routes <- sum(sapply(routes, `[[`, "prix_km"))
  cat(sprintf("  Sous-total groupe %d : %.2f km | %d véhicule(s)\n",
              groupe_id, cout_routes, nb_voitures_grp))
  
  # Accumulation dans les variables globales
  total_price    <- total_price    + cout_routes
  total_voitures <- total_voitures + nb_voitures_grp
  resultats[[groupe_id]] <- routes
}

# --- Résumé financier ---------------------------------------------------------
frais_depots   <- sum(depots$frais)
cout_vehicules <- total_voitures * COUT_PAR_VEHICULE
cout_total     <- total_price + frais_depots + cout_vehicules

cat("\n========== RÉSUMÉ FINANCIER ==========\n")
cat(sprintf("  Frais de routage                : %.2f\n",  total_price))
cat(sprintf("  Frais d'installation des dépôts : %.2f\n",  frais_depots))
cat(sprintf("  Coût des véhicules (%d x %d)   : %.2f\n",   total_voitures, COUT_PAR_VEHICULE, cout_vehicules))
cat(sprintf("  --------------------------------------\n"))
cat(sprintf("  COÛT TOTAL                      : %.2f\n",  cout_total))
cat(sprintf("  Nombre total de véhicules        : %d\n",   total_voitures))