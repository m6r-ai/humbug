"""French language strings for the UI."""

from desktop.language.language_strings import LanguageStrings


def get_french_strings() -> LanguageStrings:
    """
    Get the French language strings.

    Returns:
        LanguageStrings object with all French text
    """
    return LanguageStrings(
        # Window titles
        about_title="À propos de Humbug",

        # Welcome widget
        welcome_message=(
            "Bienvenue dans Humbug ! Il semble que vous n'ayez pas encore configuré d'IA ?\n\n"
            "Pour commencer à utiliser les fonctionnalités IA, veuillez ouvrir les « Paramètres » de l'application,\n"
            "faites défiler jusqu'à la section « Configuration des backends IA » et configurez au moins un backend IA."
        ),
        welcome_button="Ouvrir les Paramètres",

        # Menu names
        humbug_menu="Humbug",
        file_menu="Fichier",
        mindspace_menu="Espace mental",
        edit_menu="Édition",
        view_menu="Affichage",

        # File menu items
        about_humbug="À propos de Humbug",
        quit_humbug="Quitter Humbug",
        new_mindspace="Nouvel espace mental",
        new_conversation="Nouvelle conversation",
        new_file="Nouveau fichier",
        new_terminal="Nouveau terminal",
        open_mindspace="Ouvrir espace mental...",
        open_conversation="Ouvrir conversation...",
        open_file="Ouvrir fichier...",
        open_preview="Ouvrir aperçu...",
        open_diff="Ouvrir diff...",
        save="Enregistrer",
        save_as="Enregistrer sous...",
        close_mindspace="Fermer l'espace mental",
        close_tab="Fermer l'onglet",
        settings="Paramètres",
        recent_mindspaces="Ouvrir un espace mental récent",
        take_tour="Faire une visite guidée",

        # Tab bar context menu items
        close_tabs_to_left="Fermer les onglets à gauche",
        close_tabs_to_right="Fermer les onglets à droite",
        close_other_tabs="Fermer les autres onglets",
        close_column="Fermer la colonne",
        move_tab_to_left_column="Déplacer l'onglet vers la colonne de gauche",
        move_tab_to_right_column="Déplacer l'onglet vers la colonne de droite",
        move_tab_to_new_column="Déplacer l'onglet vers une nouvelle colonne",
        move_tab_left="Déplacer l'onglet à gauche",
        move_tab_right="Déplacer l'onglet à droite",
        move_tab_to_start="Déplacer l'onglet au début",
        move_tab_to_end="Déplacer l'onglet à la fin",

        # Edit menu items
        submit_message="Envoyer le message",
        undo="Annuler",
        redo="Rétablir",
        cut="Couper",
        copy="Copier",
        paste="Coller",
        select_all="Tout sélectionner",
        find="Rechercher",
        find_replace="Rechercher et remplacer",
        goto_line="Aller à la ligne",
        mindspace_search="Recherche globale",
        quick_switcher="Sélecteur rapide",
        quick_switcher_placeholder="Rechercher fichiers, conversations et onglets ouverts...",
        quick_switcher_prefix_hint="> commandes   @ conversations   :ligne   fichier:ligne",
        quick_switcher_goto_line="Aller à la ligne {0}",
        quick_switcher_limited="Limité aux {0} premiers fichiers",
        mindspace_settings="Paramètres de l'espace mental",
        conversation_settings="Paramètres de conversation",

        # View menu items
        display_theme="Thème d'affichage",
        zoom_in="Zoom avant",
        zoom_out="Zoom arrière",
        reset_zoom="Réinitialiser le zoom",
        open_mindspace_log="Registre de l'espace mental",
        open_humbug_shell="Shell Humbug",
        open_token_usage="Utilisation des tokens",
        show_tab_overview="Afficher les onglets ouverts",
        show_tab_carousel="Afficher le carrousel d'onglets",
        show_all_columns="Afficher toutes les colonnes",
        split_column_left="Diviser la colonne à gauche",
        split_column_right="Diviser la colonne à droite",
        merge_column_left="Fusionner avec la colonne de gauche",
        merge_column_right="Fusionner avec la colonne de droite",
        swap_column_left="Échanger la colonne gauche",
        swap_column_right="Échanger la colonne de droite",
        next_message="Message Suivant",
        previous_message="Message Précédent",
        next_hunk="Modification Suivante",
        previous_hunk="Modification Précédente",
        prompt_markers="Marqueurs de prompts",

        # Message roles
        role_you="Vous",
        role_you_queued="Vous (en attente)",
        role_connected="{model} connecté",
        role_assistant="Réponse de {model}",
        role_reasoning="Raisonnement de {model}",
        role_system="Humbug",
        role_tool_call="Appel d'outil",
        role_tool_result="Résultat de l'outil",

        # Message labels
        highlighting="Mise en évidence : {syntax}",

        # Find widget
        find_placeholder="Rechercher",
        find_no_matches="Aucun résultat",
        find_match_count="{current} sur {total}",
        find_match_case="Respecter la casse",
        find_use_whole_word="Mot entier",
        find_use_regexp="Utiliser une expression régulière",
        find_invalid_regexp="Expression invalide",
        replace_placeholder="Remplacer",
        replace_button="Remplacer",
        replace_all_button="Remplacer tout",
        replace_count="{count} remplacé(s)",

        # Go to line dialog
        goto_line_title="Aller à la ligne",
        goto_line_label="Numéro de ligne :",

        # Input widget
        processing_message="Discuter avec {model} (Échap pour annuler, {key} pour envoyer)",
        input_prompt="Discuter avec {model} ({key} pour envoyer)",
        command_prompt="Commande (Entrée ou {key} pour envoyer)",
        editing_message=(
            "Modification du message — l'envoi supprimera ce message et tous les suivants ({key} pour "
            "envoyer)"
        ),

        # AI thinking message
        ai_thinking="L'IA réfléchit...",

        # Dialog and settings
        cancel="Annuler",
        ok="OK",
        apply="Appliquer",
        discard="Abandonner",
        yes="Oui",
        no="Non",

        # User Settings dialog - AI backends section
        display_settings="Paramètres d'affichage",
        ai_backend_config="Configuration des backends d'IA",
        enable_backend="Activer le backend",
        api_key="Clé API",
        api_url="URL API (optionnel)",
        anthropic_backend="Anthropic",
        deepseek_backend="DeepSeek",
        google_backend="Google",
        zai_backend="Zai",
        mistral_backend="Mistral",
        openai_backend="OpenAI",
        ollama_backend="Ollama",
        ollama_cloud_backend="Ollama Cloud",
        xai_backend="xAI",
        vllm_backend="vLLM",

        # User Settings dialog - other settings
        select_language="Langue",
        font_size="Taille de police",
        theme_system="Automatique",
        font_ligatures="Activer les ligatures de police",
        theme_dark="Sombre",
        theme_light="Clair",
        theme_color_blind="Daltonien",
        theme_ocean_light="Océan Clair",
        theme_light_default="Par défaut",
        theme_custom="Thème personnalisé",
        theme_custom_manually="Manuel",
        customize_colors="Personnaliser les couleurs…",
        file_sort_order="Ordre de tri des fichiers",
        sort_directories_first="Dossiers en premier",
        sort_alphabetical="Alphabétique",

        # User Settings dialog - external file access
        external_file_access="Accès aux fichiers",
        allow_external_file_access="Autoriser l'IA à lire des fichiers en dehors du mindspace",
        external_file_allowlist="Chemins autorisés (motifs glob, un par ligne) :",
        external_file_denylist="Chemins toujours refusés (motifs glob, un par ligne) :",

        # User Settings dialog - external HTTP access
        settings_network_access="Accès réseau",
        external_http_access="Accès réseau",
        allow_external_http_access="Autoriser l'IA à récupérer les URL autorisées sans demander",
        external_http_allowlist="URL approuvées automatiquement "
                                "(une par ligne, ex. api.example.com ou https://api.example.com:8443) :",
        external_http_denylist="URL toujours refusées (une par ligne, ex. localhost ou 10.0.0.0/8) :",

        # Mindspace tree
        mindspace_label_none="Aucun espace mental actif",
        window_title="Humbug : {}",
        mindspace_name_tooltip="Cliquer pour changer d'espace mental",
        mindspace_files="Fichiers",
        mindspace_vcs="Fichiers modifiés",
        mindspace_vcs_no_repo="Aucun dépôt trouvé",
        mindspace_vcs_root="Racine de l'espace mental",
        mindspace_conversations="Conversations",
        mindspace_missions="Missions",
        mindspace_missions_empty=(
            "Aucune mission pour l'instant. Lancez-en une avec + "
            "pour confier un objectif à une équipe d'IA."
        ),
        mindspace_mission_open="Ouvrir dans le Centre de missions",
        pinned_section="Épinglés",
        mindspace_preview="Aperçu",
        mindspace_expand_sidebar="Développer la barre latérale",
        mindspace_collapse_sidebar="Réduire la barre latérale",
        mindspace_search_placeholder="Rechercher",
        mindspace_search_options="Options de recherche",
        mindspace_search_whole_word="Mot entier",
        mindspace_search_empty_state="Prêt à rechercher",
        mindspace_search_no_results="Aucun résultat",
        mindspace_search_path_match="Correspondance dans le chemin",
        mindspace_search_results="{0} correspondances dans {1} fichiers",
        mindspace_search_results_limited="Résultats limités à {0} correspondances",
        mindspace_search_include_hidden="Inclure les dossiers cachés",

        # Mindspace folders dialog
        mindspace_folders_title="Configurer les dossiers de l'espace mental",
        mindspace_path="Chemin de l'espace mental",
        humbug_folder='Créer le dossier ".humbug"',
        menai_lib_folder='Créer le dossier "menai-lib"',
        src_folder='Créer le dossier "src"',

        # Mindspace settings
        model_settings="Paramètres du modèle",
        editor_settings="Paramètres de l'éditeur",
        use_soft_tabs="Utiliser des tabulations douces",
        tab_size="Taille de tabulation",
        backup_settings="Paramètres de sauvegarde",
        auto_backup="Sauvegarde automatique",
        backup_interval="Intervalle de sauvegarde (secondes)",
        terminal_settings="Paramètres du terminal",
        terminal_settings_description=(
            "Configurer le comportement du tampon de défilement du terminal. Le tampon de défilement "
            "stocke l'historique de sortie du terminal que vous pouvez faire défiler."
        ),
        terminal_fixed_width_enabled="Activer la largeur fixe",
        terminal_fixed_width="Largeur fixe (colonnes)",
        terminal_scrollback_enabled="Limiter le tampon de défilement",
        terminal_scrollback_lines="Lignes de défilement",
        terminal_close_on_exit="Fermer le terminal à la sortie du shell",
        tool_settings="Paramètres des outils IA",
        tools_description="Activer ou désactiver des outils individuels pour cet espace mental",

        # Diff view settings
        diff_settings="Paramètres du diff",
        diff_view_mode="Affichage du diff",
        diff_view_inline="En ligne",
        diff_view_side_by_side="Côte à côte",
        diff_show_side_by_side="Afficher côte à côte",
        diff_show_inline="Afficher en ligne",

        # Unified settings dialog
        settings_all_mindspaces="Tous les espaces mentaux",
        settings_this_mindspace="Cet espace mental",
        settings_display="Affichage",
        settings_file_access="Accès aux fichiers",
        settings_ai_backends="Backends IA",
        settings_ai_model="Modèle IA",
        settings_ai_tools="Outils IA",
        settings_editor="Éditeur",
        settings_diff="Diff",
        settings_terminal="Terminal",
        settings_conversation="Conversation",
        settings_tabs="Tabulations",
        settings_journal="Journal",

        journal_settings="Journal",
        journal_checkpoint_interval="Intervalle des points de contrôle (secondes)",
        journal_watched_section="Arborescence surveillée",
        journal_watched_section_description=(
            "Les modifications sous une entrée ignorée ne sont pas enregistrées. Les entrées "
            "sont des motifs glob, mis en correspondance comme les listes d'accès aux fichiers : "
            "un nom correspond à ce nom entier n'importe où dans l'arborescence, jamais à un nom "
            "plus long, donc venv ne correspond pas à venvity, et terminez une entrée par /** "
            "pour inclure tout ce qui se trouve sous un chemin. .humbug et .git sont toujours "
            "ignorés."
        ),
        journal_pruned_paths="Fichiers, répertoires et chemins ignorés",

        # Conversation settings
        model_info="Informations sur le modèle",
        settings_model_label="Modèle IA",
        settings_temp_label="Température",
        settings_context_label="Fenêtre de contexte",
        settings_max_output_label="Jetons de sortie maximum",
        settings_tokens_label="jetons",
        settings_reasoning_label="Capacités de raisonnement",
        settings_no_reasoning="Sans raisonnement",
        settings_hidden_reasoning="Raisonnement caché",
        settings_visible_reasoning="Raisonnement visible",
        settings_reasoning_effort_label="Effort de raisonnement",
        settings_effort_none="Aucun",
        settings_effort_minimal="Minimal",
        settings_effort_low="Faible",
        settings_effort_medium="Moyen",
        settings_effort_high="Élevé",
        settings_effort_xhigh="Très élevé",
        settings_effort_max="Maximum",
        settings_apply_to_all_conversations=(
            "Définir par défaut pour cette conversation et toutes les conversations ouvertes"
        ),
        settings_apply_to_open_conversations="Appliquer à toutes les conversations ouvertes",
        settings_applied_to_all_conversations="Appliqué",
        settings_apply_to_all_confirm_title="Appliquer à toutes les conversations ?",
        settings_apply_to_all_confirm_message=(
            "Cela modifiera le modèle, le fournisseur, la température et les paramètres de raisonnement "
            "pour chaque conversation actuellement ouverte, et les définira comme valeurs par défaut pour "
            "les nouvelles conversations. Cette action est irréversible. Continuer ?"
        ),

        # File dialog titles
        file_dialog_open_conversation="Ouvrir une conversation",
        file_dialog_open_file="Ouvrir un fichier",
        file_dialog_save_file="Enregistrer le fichier",
        file_dialog_new_mindspace="Créer un nouvel espace mental",
        file_dialog_open_mindspace="Ouvrir un espace mental",
        file_dialog_attach_file="Joindre un fichier",

        # File dialog filters
        file_filter_all="Tous les fichiers (*.*)",
        file_filter_conversation="Fichiers de conversation (*.conv)",

        # Dialog titles
        mindspace_error_title="Erreur d'espace mental",
        conversation_error_title="Erreur de conversation",
        settings_error_title="Erreur de paramètres",
        error_opening_file_title="Erreur lors de l'ouverture du fichier",
        error_saving_file_title="Erreur lors de l'enregistrement du fichier",
        save_changes_title="Enregistrer les modifications ?",
        confirm_delete_title="Confirmer la suppression",
        file_error_title="Erreur de fichier",
        preview_error_title="Erreur d'aperçu",
        cancel_conversation_title="Annuler la conversation ?",

        # Messages
        confirm_delete_message="Êtes-vous sûr de vouloir supprimer {0} ?",
        delete_warning_detail=(
            "Tout onglet ouvert sera fermé sans enregistrement. L'élément est déplacé "
            "vers la corbeille, d'où il peut être restauré."
        ),
        delete_recorded_warning_detail=(
            "Tout onglet ouvert sera fermé sans enregistrement. Son contenu est d'abord "
            "enregistré, de sorte que la suppression peut être annulée depuis le panneau "
            "Modifications."
        ),
        error_deleting_file="Impossible de supprimer le fichier : {0}",
        error_title_rename="Erreur de renommage",
        error_rename_exists="Une conversation nommée '{0}' existe déjà.",
        error_rename_failed="Impossible de renommer la conversation : {0}",
        unsaved_changes="Voulez-vous enregistrer les modifications de {0} ?",
        mindspace_exists_error="L'espace mental existe déjà dans le répertoire sélectionné.",
        mindspace_already_open_error="Cet espace mental est déjà ouvert dans une autre fenêtre.",
        close_button="Fermer",
        confirm_close="Confirmer la fermeture",
        could_not_open="Impossible d'ouvrir {} : {}",
        could_not_save="Impossible d'enregistrer {} : {}",
        error_creating_mindspace="Échec de la création de l'espace mental: {0}",
        error_opening_mindspace="Échec de l'ouverture de l'espace mental: {0}",
        error_restoring_mindspace="Échec de la restauration de l'état de l'espace mental: {0}",
        error_saving_mindspace="Échec de l'enregistrement de l'état de l'espace mental: {0}",
        error_creating_conversation="Échec de la création de la conversation : {}",
        error_opening_conversation="Impossible de charger {} : {}",
        error_forking_conversation="Impossible de dupliquer la conversation : {}",
        error_opening_preview="Impossible d'ouvrir l'aperçu : {}",
        error_saving_mindspace_settings="Échec de l'enregistrement des paramètres : {}",
        error_saving_user_settings="Échec de l'enregistrement des paramètres utilisateur : {}",
        cancel_conversation="Êtes-vous sûr de vouloir arrêter la réponse actuelle de l'IA ? "
            "Cela mettra fin à la conversation en cours et peut entraîner des réponses incomplètes.",

        initialize_mindspace_title="Initialiser l'espace mental",
        initialize_mindspace_message=(
            "Aucun espace mental n'a été trouvé à :\n\n{0}\n\n"
            "Voulez-vous initialiser ce dossier comme espace mental ?"
        ),

        open_in_new_window="Ouvrir l'espace mental dans une nouvelle fenêtre...",
        open_in_new_window_title="Ouvrir dans une nouvelle fenêtre",
        open_in_new_window_already_open=(
            "Cet espace mental est déjà ouvert dans une autre fenêtre Humbug (processus {}).\n\n"
            "Deux fenêtres ne peuvent pas partager un même espace mental ; basculez plutôt vers la fenêtre existante."
        ),
        open_in_new_window_already_here="Cet espace mental est déjà ouvert dans cette fenêtre.",
        open_in_new_window_failed="Impossible de démarrer une nouvelle fenêtre Humbug :\n\n{}",
        open_in_new_window_choose_folder="Choisir un dossier...",
        mindspace_open_elsewhere_tooltip=(
            "{} est déjà ouvert dans une autre fenêtre Humbug et ne peut donc pas être ouvert ici"
        ),

        # Status bar
        editor_status="Ligne {line}, Colonne {column} | {encoding} | {line_ending} | {type}",
        conversation_status=(
            "Modèle : {model}  |  Fournisseur : {provider}  |  {reasoning}  |  {temperature}  |  "
            "Jetons d'Entrée : {input_tokens} / {max_input_tokens}  |  "
            "Total Entrée : {total_input_tokens}  |  "
            "Jetons de Sortie : {output_tokens} / {max_output_tokens}  |  "
            "Total Sortie : {total_output_tokens}"
        ),
        conversation_status_temperature="Temp : {temperature:.1f}",
        conversation_status_no_temperature="Temp : N/D",
        conversation_status_reasoning="Raisonnement : {effort}",
        conversation_status_no_reasoning="Raisonnement : N/D",
        conversation_status_rate_limited="Limite de requêtes atteinte — nouvelle tentative dans {delay}s…",
        terminal_status="Terminal : {name} ({columns}x{rows})",
        system_status="Statut du système",
        log_status="Registre",
        log_status_entries="Registre : entrées {first:,}-{last:,} sur {total:,}",
        preview_status="Aperçu : {path}",
        diff_status="Diff : {path} | {rows} lignes modifiées",

        # Mindspace File Tree Edit Menu Errors and Options
        pin="Épingler",
        unpin="Détacher",
        rename="Renommer",
        delete="Supprimer",
        open_in_editor="Ouvrir dans l'éditeur",
        open_in_preview="Ouvrir dans l'aperçu",
        open_in_diff="Ouvrir dans le diff",
        open_in_conversation="Ouvrir dans la conversation",
        duplicate="Dupliquer",
        sort_by="Trier par",
        sort_by_name="Trier par nom",
        sort_by_creation_time="Trier par date de création",
        file_name="Nom du fichier",
        rename_error_exists="Un fichier avec ce nom existe déjà.",
        rename_error_generic="Impossible de renommer le fichier : ",
        file_creation_error_title="Erreur de création de fichier",
        file_creation_error="Impossible de créer le fichier : ",

        # File and folder creation
        new_folder="Nouveau Dossier",
        new_folder_title="Créer un Nouveau Dossier",
        folder_name="Nom du dossier",
        new_file_title="Créer un Nouveau Fichier",
        confirm_delete_item_message="Êtes-vous sûr de vouloir supprimer {0} ?",
        error_folder_not_empty="Impossible de supprimer le dossier : le dossier n'est pas vide.",
        error_creating_folder="Impossible de créer le dossier : {0}",

        # Trash operations
        trash="Corbeille",
        trash_empty_message="La corbeille est vide.",
        trash_no_mindspace_message="Aucun espace de travail ouvert.",
        trash_unknown_location="Emplacement inconnu",
        trash_restore="Restaurer",
        trash_delete_forever="Supprimer définitivement",
        trash_empty_trash_action="Vider la corbeille",
        trash_confirm_delete_forever_title="Supprimer définitivement",
        trash_confirm_delete_forever_message=(
            "Êtes-vous sûr de vouloir supprimer définitivement {0} ? Cette action est irréversible."
        ),
        trash_confirm_empty_title="Vider la corbeille",
        trash_confirm_empty_message=(
            "Êtes-vous sûr de vouloir supprimer définitivement tout le contenu de la corbeille ? "
            "Cette action est irréversible."
        ),
        trash_restore_failed_title="Échec de la restauration",
        trash_restore_failed_message="Échec de la restauration de {0} : {1}",
        trash_time_just_now="À l'instant",
        trash_time_minutes_ago="il y a {0} min",
        trash_time_hours_ago="il y a {0} h",
        trash_time_days_ago="il y a {0} j",

        journal="Journal",
        changes_no_mindspace_message="Ouvrez un mindspace pour voir ses modifications r\u00e9centes.",
        changes_empty_message="Aucune modification n'a encore \u00e9t\u00e9 enregistr\u00e9e.",
        changes_until="Modifications jusqu'à {0} inclus",
        changes_since_action="Afficher les modifications jusqu'à une date incluse…",
        changes_show_all_action="Afficher toutes les modifications",
        changes_revert_file_action="Annuler cette modification",
        changes_restore_to_point_action="Revenir à cette modification",
        changes_view_this_version_action="Voir la version produite par cette modification",
        changes_view_replaced_action="Voir la version remplac\u00e9e par cette modification",
        changes_compare_action="Comparer la version remplac\u00e9e avec celle-ci",
        changes_version_unavailable=(
            "Cette version ne peut pas \u00eatre affich\u00e9e : son contenu n'est plus "
            "conserv\u00e9, ou il ne s'agit pas de texte et le fichier a chang\u00e9 depuis."
        ),
        changes_this_version_unavailable=(
            "Cette modification a supprimé le fichier : elle n'a donc pas de version propre."
        ),
        changes_revert_title="Annuler des modifications",
        changes_revert_confirm=(
            "Annuler {0} modification(s) ? Chaque fichier concern\u00e9 revient \u00e0 l'\u00e9tat "
            "qu'il avait avant. Les modifications faites en dehors de Humbug ne sont pas "
            "enregistr\u00e9es et ne sont donc pas annul\u00e9es."
        ),
        changes_revert_result="{0} chemin(s) annul\u00e9(s), {1} impossible(s).",
        changes_restore_to_point_confirm=(
            "Annuler {0} modification(s) enregistrée(s) après celle-ci ? Chaque fichier "
            "concerné revient à l'état qu'il avait à cette modification. Les modifications "
            "faites en dehors de Humbug ne sont pas enregistrées, l'espace mental n'est "
            "donc peut-être pas exactement tel qu'il était."
        ),
        changes_bucket_today="Aujourd'hui",
        changes_bucket_earlier="Plus t\u00f4t",
        changes_older_not_shown="{0} modification(s) plus ancienne(s) non affich\u00e9e(s)",
        changes_size_warning=(
            "Le journal des modifications occupe {0:.0f} Mo. Faites un clic droit ici "
            "pour oublier l'historique ancien."
        ),
        changes_forget_through_action="Oublier cette modification et toutes les précédentes",
        changes_forget_all_action="Oublier toutes les modifications",
        changes_forget_title="Oublier des modifications",
        changes_forget_confirm=(
            "Oublier {0} ? Ces modifications ne pourront plus être restaurées, et tout "
            "contenu détenu uniquement par le journal sera supprimé. Cette action est "
            "irréversible."
        ),
        changes_forget_scope_through="cette modification et toutes les précédentes",
        changes_forget_scope_all="toutes les modifications enregistrées",
        changes_forget_result="{0} modification(s) oubli\u00e9e(s) et {1:.0f} Mo r\u00e9cup\u00e9r\u00e9s.",
        editor_read_only_marker=" (version ant\u00e9rieure)",

        # Tool tips
        tooltip_copy_contents="Copier tout le contenu",
        tooltip_save_contents="Enregistrer le contenu dans un fichier",
        tooltip_copy_message="Copier le message dans le presse-papiers",
        tooltip_save_message="Enregistrer le message au format markdown",
        tooltip_fork_message="Dupliquer la conversation à partir de ce message",
        tooltip_delete_from_message="Supprimer la conversation à partir d'ici",
        tooltip_edit_message="Modifier ce message",
        tooltip_submit_message="Envoyer le message",
        tooltip_stop_message="Arrêter le traitement du message",
        tooltip_settings_message="Ouvrir les paramètres de la conversation",
        tooltip_attach_file="Joindre un fichier",
        tooltip_cancel_edit="Annuler la modification",
        tooltip_expand_message="Étendre le message",
        tooltip_collapse_message="Réduire le message",
        warning_file_too_large=(
            "'{filename}' fait {size_kb}Ko, ce qui dépasse la limite recommandée de 100Ko. "
            "Les fichiers volumineux peuvent utiliser beaucoup de fenêtre de contexte. Joindre quand même ?"
        ),
        tooltip_show_attachments="Afficher les pièces jointes",
        tooltip_hide_attachments="Masquer les pièces jointes",
        error_pdf_unsupported=(
            "Impossible de joindre '{filename}'. {reason}"
        ),
        error_pdf_extraction_failed=(
            "Impossible de joindre '{filename}' : l'extraction du texte a échoué. {reason}"
        ),
        error_docx_unsupported=(
            "Impossible de joindre '{filename}'. {reason}"
        ),
        error_docx_extraction_failed=(
            "Impossible de joindre '{filename}' : l'extraction du texte a échoué. {reason}"
        ),

        delete_from_here_title="Supprimer les messages",
        delete_from_here_message=(
            "Êtes-vous sûr de vouloir supprimer ce message et tous les messages suivants ? Cette action ne peut "
            "pas être annulée."
        ),

        # Move operation strings
        move_file_title="Déplacer le fichier",
        move_folder_title="Déplacer le dossier",
        move_file_confirmation="Êtes-vous sûr de vouloir déplacer le fichier '{0}' ?",
        move_folder_confirmation="Êtes-vous sûr de vouloir déplacer le dossier '{0}' ?",
        move_from_label="De :",
        move_to_label="Vers :",
        move_button="Déplacer",
        move_error_title="Erreur de déplacement",
        move_error_exists="Un fichier ou dossier avec ce nom existe déjà à la destination.",
        move_error_failed="Impossible de déplacer l'élément : {0}",
        move_error_protected="Impossible de déplacer les dossiers système (conversations, .humbug).",

        # Inline editor validation errors
        error_empty_name="Le nom ne peut pas être vide",
        error_invalid_characters="Le nom contient des caractères invalides : \\ / : * ? \" < > |",
        error_validation_failed="Impossible de valider le nom",
        error_invalid_path="Chemin de fichier invalide",
        error_title="Erreur",

        # File duplication errors
        error_duplicating_file="Impossible de dupliquer le fichier : {0}",

        # File extension change confirmation
        rename_change_extension_title="Changer le type de fichier ?",
        rename_change_extension_message="Vous modifiez l'extension de fichier de '{0}' en '{1}'."
            " Cela peut changer la façon dont le fichier est traité. Êtes-vous sûr ?",

        # Tool use
        approve_tool_call="Approuver",
        i_am_unsure_about_tool_call="Je ne suis pas sûr à propos",
        reject_tool_call="Rejeter",
        auto_approve_file_changes=(
            "Approuver automatiquement les modifications de fichiers jusqu'à votre prochain message"
        ),
        interruptible_wait_message="Attente de {duration} secondes \u2014 {remaining} restantes...",
        finish_waiting_now="Terminer l'attente maintenant",
        retry_error="Réessayer",

        # Update checker
        check_for_updates="Vérifier les mises à jour...",
        update_current_version="Version actuelle : {0}",
        update_checking="vérification...",
        update_up_to_date="Vous êtes à jour.",
        update_available_message="La version {0} est disponible — cliquez pour télécharger.",
        update_check_failed="Impossible de vérifier les mises à jour. Vérifiez votre connexion réseau.",
        update_tooltip="Humbug {0} disponible — cliquez pour la page de version",
        tab_overview_tooltip="Afficher tous les onglets ouverts",
        tab_carousel_tooltip="Afficher le carrousel d'onglets",
        check_for_updates_setting="Vérifier automatiquement les mises à jour",

        # Ollama pull
        ollama_pull_label="Télécharger un modèle",
        ollama_pull_placeholder="Nom du modèle (ex. llama3.2)",
        ollama_pull_button="Télécharger",
        ollama_pull_pulling="Téléchargement de {0}…",
        ollama_pull_success="« {0} » installé avec succès.",
        ollama_pull_model_not_found="Modèle introuvable — vérifiez le nom sur ollama.com/library.",
        ollama_pull_not_running="Impossible de se connecter à Ollama — est-il en cours d'exécution ?",
        ollama_pull_error="Échec du téléchargement : {0}",
        ollama_update_local_models="Mettre à jour les modèles locaux",
        update_models="Mettre à jour les modèles",
        remove_fetched_models="Supprimer les modèles récupérés…",
        fetching_models="Récupération…",
        unknown_provider="Fournisseur inconnu.",
        fetch_added_models="{0} nouveau(x) modèle(s) ajouté(s).",
        fetch_already_up_to_date="Liste déjà à jour.",
        ollama_no_installed_models="Aucun modèle installé trouvé.",
        ollama_added_models="{0} modèle(s) ajouté(s).",
        ollama_already_up_to_date="Liste des modèles locaux déjà à jour.",
        test_connection="Tester la connexion",
        testing_connection="Test de connexion en cours…",
        connection_successful="Connexion réussie.",

        # Settings dialog - AI model page
        settings_provider="Fournisseur",
        settings_all_providers="Tous les fournisseurs",

        # Fetched model manager dialog
        fetched_models_title="Modèles récupérés — {0}",
        no_fetched_models="Aucun modèle récupéré pour ce fournisseur.",
        fetched_models_close="Fermer",

        # Onboarding product tour
        tour_step_of="Étape {0} sur {1}",
        tour_back_button="Précédent",
        tour_skip_button="Ignorer la visite",
        tour_next_button="Suivant",
        tour_finish_button="Commencer à utiliser Humbug",
        tour_welcome_title="Bienvenue dans Humbug",
        tour_welcome_description=(
            "Humbug vous aide à collaborer avec l'IA sur vos projets — discutez, modifiez des fichiers, "
            "exécutez des terminaux et examinez les modifications, le tout dans un seul espace de travail. "
            "Faisons une visite rapide."
        ),
        tour_start_here_title="Commencez ici",
        tour_start_here_description=(
            "Cliquez ici pour créer ou ouvrir un espace mental — votre espace de travail de projet dans Humbug."
        ),
        tour_open_conversation_title="Ouvrir une conversation",
        tour_open_conversation_description=(
            "Ouvrez vos conversations ici — utilisez + pour en commencer une nouvelle, "
            "ou l'icône de dossier pour les organiser."
        ),
        tour_workspace_title="Votre espace de travail",
        tour_workspace_description=(
            "Les conversations et autres onglets s'ouvrent ici. C'est ici que vous ferez l'essentiel de votre travail."
        ),
        tour_key_action_title="Envoyer un message",
        tour_key_action_description="Tapez un message et appuyez sur Envoyer (ou {0}) pour discuter avec l'IA.",
        tour_output_title="Historique de la conversation",
        tour_output_description=(
            "Les réponses de l'IA et l'historique de votre conversation apparaissent ici au fil de la discussion."
        ),
        tour_missions_title="Missions",
        tour_missions_description=(
            "Pour les travaux plus importants, lancez une mission : une IA principale planifie le travail, en "
            "confie des parties à des assistants et vous demande avant toute action risquée. Vos missions sont "
            "listées ici, chacune dans son propre onglet."
        ),
        tour_navigation_title="Navigation",
        tour_navigation_description=(
            "Passez d'un panneau à l'autre (Conversations, Fichiers, Recherche, Aperçu, etc.) "
            "grâce à cette barre latérale."
        ),
        tour_help_title="Paramètres et aide",
        tour_help_description=(
            "Ouvrez les Paramètres ici à tout moment. Vous pouvez relancer cette visite depuis "
            "Humbug → Faire une visite guidée."
        ),

        fetched_models_remove="Supprimer",

        fetch_error_invalid_key="Clé API invalide — veuillez vérifier votre clé et réessayer.",
        fetch_error_access_denied=(
            "Accès refusé ({0}) — votre clé n'a peut-être pas la permission de lister les modèles."
        ),
        fetch_error_not_found="Point de terminaison des modèles introuvable ({0}) — vérifiez l'URL de l'API.",
        fetch_error_rate_limited="Limite de requêtes atteinte ({0}) — patientez un moment puis réessayez.",
        fetch_error_server_error="Erreur serveur du fournisseur ({0}) — réessayez plus tard.",
        fetch_error_connection="Impossible de se connecter — vérifiez l'URL et votre réseau.",
        fetch_error_timeout="Délai d'attente dépassé — le fournisseur a mis trop de temps à répondre.",
        fetch_error_generic="Échec : {0}",
        stream_error_interrupted="La connexion a été interrompue avant la fin de la réponse. Veuillez réessayer.",
        stream_error_no_backend=(
            "Aucun service IA n'est configuré pour le fournisseur de ce modèle — "
            "vérifiez vos paramètres de services IA."
        ),
        stream_error_access_denied="Accès refusé ({0}) — votre compte n'a peut-être pas accès à ce modèle.",

        mission_control="Centre de missions",
        mission_subtitle="Planifiez, déléguez et approuvez au même endroit",
        mission_hero_title="Que doit faire votre équipe IA pour vous ?",
        mission_hero_subtitle=(
            "Décrivez le travail dans la zone ci-dessous : votre équipe IA le planifie, le réalise et vous rend compte."
        ),
        mission_examples_label="Essayez par exemple",
        mission_example_1="Analyser ce projet et rédiger une brève présentation de son architecture",
        mission_example_2="Trouver les tests en échec et les corriger",
        mission_example_3="Ajouter une validation des saisies au formulaire de paramètres, avec des tests",
        mission_new="Nouvelle mission",
        mission_status_planning="Planification",
        mission_status_running="En cours",
        mission_status_needs_you="Votre avis est requis",
        mission_status_idle="En attente de vous",
        mission_status_completed="Terminée",
        mission_status_stopped="Arrêtée",
        mission_progress="{0} % terminé",
        mission_stop="Arrêter",
        mission_stat_completed="Terminées",
        mission_stat_in_progress="En cours",
        mission_plan_title="Plan de mission",
        mission_plan_empty="Le plan s'affichera ici dès que l'IA principale l'aura rédigé.",
        mission_task_pending="En attente",
        mission_task_in_progress="En cours",
        mission_task_completed="Terminée",
        mission_task_blocked="Bloquée",
        mission_agents_title="Agents",
        mission_lead_look="Apparence du responsable",
        mission_look_classic="Classique",
        mission_look_rounded="Arrondie",
        mission_lead_look_tip="Choisissez l’apparence du robot qui mène chaque mission. Les assistants ont les deux apparences.",
        mission_agents_active="{0} actif(s)",
        mission_agents_empty=(
            "Aucune conversation n'est ouverte pour cette mission. Ouvrez la conversation principale "
            "pour continuer."
        ),
        mission_agent_lead="Responsable de mission",
        mission_agent_delegate="Agent délégué",
        mission_agent_thinking="Réflexion…",
        mission_agent_working="Utilise {0}",
        mission_agent_waiting="Attend votre approbation",
        mission_agent_idle="Inactif",
        mission_agent_error="Arrêté sur une erreur",
        mission_inbox_title="Décisions en attente",
        mission_approve="Approuver",
        mission_unsure="Pas sûr",
        mission_reject="Refuser",
        mission_destructive="Destructif",
        mission_decision_from="De {0}",
        mission_activity_title="Activité récente",
        mission_activity_empty="L'activité de cette mission s'affichera ici.",
        mission_activity_started="Mission démarrée",
        mission_activity_plan_updated="Plan mis à jour",
        mission_activity_agent_joined="{0} a rejoint la mission",
        mission_activity_turn_started="{0} a commencé à travailler",
        mission_activity_turn_finished="{0} a terminé",
        mission_activity_tool_used="{0} a utilisé {1}",
        mission_activity_approval_requested="{0} demande à utiliser {1}",
        mission_activity_approved="Vous avez approuvé {0}",
        mission_activity_rejected="Vous avez refusé {0}",
        mission_activity_guidance="Vous avez envoyé des instructions",
        mission_activity_stopped="Mission arrêtée",
        mission_activity_error="{0} s'est arrêté sur une erreur",
        mission_composer_new="Dites à Humbug ce que vous voulez accomplir… ({key} pour envoyer)",
        mission_composer_guidance="Envoyez des instructions au responsable de mission… ({key} pour envoyer)",
        mission_send="Envoyer",
        mission_error_start="Impossible de démarrer la mission : {0}",
        mission_error_send="Impossible d'envoyer à la mission : {0}",
        mission_working_close_title="Arrêter les missions en cours ?",
        mission_working_close=(
            "Ces missions sont encore en cours : {0}. Fermer maintenant arrête leur réponse en cours. "
            "Vous pourrez les reprendre à la prochaine ouverture de cet espace mental."
        ),
        mission_decision_stale="Cette demande a déjà reçu une réponse.",
        mission_lead_message_title="Dernier message du responsable de mission",
        mission_lead_waiting="Attend votre réponse",
        mission_reply="Répondre",
        mission_composer_reply="Répondez au responsable de mission… ({key} pour envoyer)",
        mission_composer_suggestion="Essayez : {0}  (Tab pour l’utiliser)",
        mission_task_progress="Avancement",
        mission_task_evidence="Preuves",
        mission_task_worked_by="Pris en charge par {0}",
        mission_task_no_update="Le responsable n'a pas encore signalé d'avancement pour cette étape.",
        mission_task_open_agent="Ouvrir la conversation",
        mission_plan_hint="Cliquez sur une étape pour voir son avancement.",
        mission_plan_filter_empty="Aucune étape ne correspond à ce filtre.",
        mission_activity_auto_continued="Le responsable a été relancé",
        mission_activity_auto_paused="En pause : aucune étape terminée après {0} relances automatiques",
        mission_status_interrupted="Interrompue",
        mission_status_replied="Répondu",
        mission_status_failed="Échouée",
        mission_resume="Reprendre",
        mission_interrupted_notice=(
            "Humbug a été fermé pendant que cette mission était en cours. Reprenez-la pour continuer "
            "là où elle s'est arrêtée."
        ),
        mission_auto_resume="Reprise auto après redémarrage",
        mission_milestone_step="Étape {0} sur {1} terminée : {2}",
        mission_milestone_round="Terminé : {0}",
        mission_milestone_next="Ensuite : {0}",
        mission_milestone_planning="Ensuite : planifier ce qui reste de l'objectif",
        mission_milestone_checks="Suite : faire réussir les vérifications de fin",
        mission_milestone_follow_up="Ensuite : planifier votre nouvelle demande",
        mission_glance_asked="Votre demande",
        mission_glance_now="Maintenant",
        mission_glance_progress="Avancement",
        mission_glance_blocked_step="Étape bloquée : {0}",
        mission_details_show="Afficher les détails",
        mission_details_hide="Masquer les détails",
        mission_working_on_message="Je traite votre message : « {0} »",
        mission_reduce_motion="Réduire les animations",
        mission_reduce_motion_tip=(
            "Afficher Mission Control sans mouvement : rien ne glisse, n'apparaît en fondu, ne pulse, "
            "ne tourne ni ne s'écrit lettre à lettre, et aucune mission terminée n'est fêtée par des confettis"
        ),
        mission_activity_resumed="Reprise après la fermeture de Humbug",
        mission_error_resume="Impossible de reprendre la mission : {0}",
        mission_decision_target="Porte sur : {0}",
        mission_decision_undoable=(
            "Réversible : le journal des modifications de fichiers de Humbug enregistre ce changement."
        ),
        mission_decision_not_undoable="Humbug ne pourra pas l'annuler une fois approuvé.",
        mission_review_request="Examiner",
        mission_status_paused="En pause",
        mission_say_paused="En pause. Je me suis arrêté là où j'en étais et je vous attends.",
        mission_pause="Pause",
        mission_pause_tip=(
            "Arrêter ce qui est en cours et attendre : rien n'est approuvé automatiquement et le "
            "responsable ne reprend pas tant que vous ne continuez pas"
        ),
        mission_unpause="Continuer",
        mission_paused_notice=(
            "Cette mission est en pause. Rien n'est approuvé automatiquement et le responsable "
            "ne continuera pas seul tant que vous n'appuyez pas sur Continuer."
        ),
        mission_activity_paused="Mise en pause",
        mission_activity_unpaused="Reprise après une pause",
        mission_everything_banner=(
            "L'approbation automatique Tout est active pour « {0} » : chaque demande d'outil, y compris la "
            "suppression de fichiers et l'exécution de commandes, est approuvée sans vous demander."
        ),
        mission_everything_turn_off="Désactiver",
        mission_retry="Réessayer",
        mission_activity_retried="Requête échouée relancée",
        mission_error_retry="Impossible de relancer la mission : {0}",
        mission_switch_to_autonomous="Passer en mode autonome",
        mission_switch_to_classic="Passer en mode classique",
        mission_mode_autonomous="Autonome",
        mission_mode_classic="Classique",
        mission_classic_title="Cette mission est en mode classique",
        mission_classic_body=(
            "Vous la pilotez depuis son onglet de conversation, donc le centre de missions ne la "
            "poursuit pas. Passez en mode autonome pour la lui confier à nouveau."
        ),
        mission_task_stop="Arrêter la tâche",
        mission_task_stopped="Arrêtée",
        mission_activity_task_stopped="Vous avez arrêté « {0} »",
        mission_activity_mode_classic="Passée en mode classique",
        mission_activity_mode_autonomous="Passée en mode autonome",
        mission_error_switch="Impossible de changer le mode de la mission : {0}",
        mission_error_stop_task="Impossible d'arrêter la tâche : {0}",
        mission_auto_approve="Approbation auto",
        mission_auto_approve_off="Désactivée",
        mission_auto_approve_safe="Actions sûres",
        mission_auto_approve_all="Tout",
        mission_auto_approve_tip=(
            "Avec Actions sûres, les modifications de fichiers que le journal enregistre sont approuvées "
            "aussitôt, et les autres demandes sûres passent par un relecteur IA, qui ne les approuve que si "
            "elles correspondent clairement à l'objectif ; tout ce dont il n'est pas sûr vous est soumis. Les "
            "actions sûres n'incluent jamais la suppression, le déplacement, l'écrasement, les commandes de "
            "terminal ni les envois réseau. Avec Tout, chaque demande est approuvée sans vous consulter."
        ),
        mission_auto_approve_all_title="Tout approuver automatiquement ?",
        mission_auto_approve_all_confirm=(
            "Pour cette mission uniquement, chaque demande sera approuvée sans vous consulter ni passer par "
            "un relecteur, y compris la suppression, le déplacement et l'écrasement de fichiers, les commandes "
            "de terminal (qui ne peuvent pas être limitées à certains fichiers), la délégation à des assistants "
            "et l'envoi de données sur le réseau. Cela dure tant que la mission s'exécute en mode autonome : "
            "choisir un autre niveau, passer en mode classique ou arrêter la mission le désactive. Votre "
            "confirmation et chaque approbation sont journalisées. N'activez cette option que pour un travail "
            "que vous acceptez de ne pas superviser."
        ),
        mission_decision_reviewing="Relecture IA…",
        mission_decision_review_note="Relecteur IA : {0}",
        mission_activity_auto_approved="Le relecteur IA a approuvé {0}",
        mission_activity_review_deferred="Le relecteur IA vous a laissé {0}",
        mission_auto_approve_note_classic=(
            "L'approbation automatique est désactivée tant que cette mission est en mode classique."
        ),
        mission_auto_approve_note_destructive=(
            "Cette demande est destructive et l'approbation automatique est réglée sur Actions sûres."
        ),
        mission_auto_approve_note_everything_paused=(
            "Cette mission approuve tout : cette demande sera approuvée quand vous poursuivrez la mission."
        ),
        mission_rename="Renommer",
        mission_rename_title="Renommer la mission",
        mission_rename_label="Nom de la mission :",
        mission_delete="Supprimer",
        mission_delete_title="Supprimer la mission",
        mission_delete_confirm="Supprimer « {0} » du centre de missions ? Ses conversations sont conservées.",
        mission_error_rename="Impossible de renommer la mission : {0}",
        mission_plan_history="Historique ({0})",
        mission_plan_history_tip="Plans que cette mission a terminés avant le travail en cours",
        mission_plan_history_title="Plans précédents",
        mission_plan_empty_next=(
            "L'IA principale rédige le plan du nouveau travail. Les plans précédents sont dans l'historique."
        ),
        mission_phase_count="{0} étapes terminées sur {1}",
        mission_activity_plan_archived="Plan terminé déplacé dans l'historique",
        mission_say_reading="Je lis {0} pour vous…",
        mission_say_writing="J'écris {0} pour vous…",
        mission_say_editing="Je modifie {0} pour vous…",
        mission_say_deleting="Je supprime {0}…",
        mission_say_files="Je range des fichiers pour vous…",
        mission_say_delegating="Je fais appel à un agent assistant pour ceci…",
        mission_say_terminal="J'exécute une commande pour vous : {0}",
        mission_say_web="Je cherche quelque chose sur le web pour vous…",
        mission_say_tool="J'utilise {0} pour vous…",
        mission_say_task="Je travaille maintenant sur « {0} » pour vous…",
        mission_say_thinking="Je réfléchis à la prochaine étape…",
        mission_say_planning="Bonjour, je suis {0} ! Je prépare un plan pour vous…",
        mission_say_hello="Bonjour, je suis {0} ! Je commence ma part…",
        mission_say_approval="J'ai besoin de votre accord : {0}",
        mission_say_reviewing="Le relecteur IA vérifie ma demande : {0}",
        mission_say_done="Tout est fait ! Puis-je faire autre chose pour vous ?",
        mission_say_reply="Je vous ai laissé un message. Répondez ci-dessous quand vous êtes prêt.",
        mission_say_stopped="Je me suis arrêté. Envoyez-moi un message pour continuer.",
        mission_say_interrupted=(
            "Humbug s'est fermé pendant que je travaillais. Appuyez sur Reprendre et je continuerai là où je "
            "m'étais arrêté."
        ),
        mission_say_helper_waiting="Un de mes assistants a besoin de votre accord.",
        mission_say_replied=(
            "Je vous ai répondu ci-dessous. Posez-moi d'autres questions ou confiez-moi une tâche."
        ),
        mission_say_ready="Prêt quand vous l'êtes.",
        mission_say_error="Un problème est survenu. Appuyez sur Réessayer, ou envoyez-moi un message.",
        mission_failed_notice=(
            "Ma dernière réponse s'est terminée par une erreur. Réessayez pour renvoyer la même requête, "
            "ouvrez ma conversation pour voir pourquoi, ou envoyez-moi un message."
        ),
        mission_show_lead_conversation="Ouvrir la conversation du responsable",
        mission_say_sleeping="Je fais une pause prévue de {0}. Je reprendrai ensuite…",
        mission_chat_title="Conversation",
        mission_chat_hint="Vos messages et les réponses du responsable, comme dans un onglet de conversation",
        mission_chat_show_earlier="Afficher les messages précédents ({0} de plus)",
        mission_chat_you="Vous",
        mission_chat_lead="Responsable de mission",
        mission_results_title="Résultats précédents",
        mission_results_hint=(
            "Chaque étape terminée avant une question de suivi est conservée ici, la plus récente en premier. "
            "Cliquez pour lire son rapport complet."
        ),
        mission_result_number="Étape {0}",
        mission_result_asked="Vous avez demandé : {0}",
        mission_result_no_report="Le responsable n'a pas donné de rapport final pour cette étape.",
        mission_say_after_reading="J'ai lu {0}, je réfléchis à la suite…",
        mission_say_after_writing="J'ai écrit {0}, je vérifie et je continue…",
        mission_say_after_editing="J'ai modifié {0}, je vérifie et je continue…",
        mission_say_after_deleting="J'ai supprimé {0}, je continue…",
        mission_say_after_files="J'ai terminé avec les fichiers, je réfléchis à la suite…",
        mission_say_after_delegating="Mon assistant a rendu compte, je lis ce qu'il a trouvé…",
        mission_say_after_terminal="J'ai exécuté {0}, je lis le résultat…",
        mission_say_after_web="J'ai obtenu une réponse du web, je la lis…",
        mission_say_after_tool="J'ai terminé avec {0}, je réfléchis à la suite…",
        mission_say_progress="{0} ({1} actions jusqu'ici)",
        mission_say_progress_one="{0} (1 action jusqu'ici)",
        mission_finish_waiting="Terminer l'attente",
        mission_wait_left="Encore {0}",
        mission_activity_started_prompt="Mission démarrée : « {0} »",
        mission_activity_guidance_prompt="Vous : « {0} »",
        mission_composer_hint_enter="Entrée pour une nouvelle ligne",
        mission_stage_asked="Votre demande",
        mission_stage_planning="L'IA planifie",
        mission_stage_working="L'équipe IA travaille",
        mission_stage_done="Travail terminé",
        mission_report_title="Mission accomplie",
        mission_report_caption="Rapport final de votre IA principale",
        mission_report_back_to_top="Revenir en haut",
        mission_status_recovering="Reconnexion",
        mission_status_stuck="Semble bloquée",
        mission_activity_recovery_scheduled="Service d'IA injoignable ; nouvel essai dans {0} s",
        mission_activity_auto_retried="Requête échouée relancée automatiquement (essai {0})",
        mission_activity_recovery_gave_up="Nouveaux essais arrêtés après {0} tentatives automatiques",
        mission_activity_loop_detected="{0} encore et encore avec le même résultat ; mission en pause",
        mission_say_reconnecting="J'ai perdu le contact avec le service d'IA. Je réessaierai moi-même sous peu…",
        mission_say_stuck="Je semble tourner en rond. Dites-moi quoi faire, ou laissez-moi continuer.",
        mission_retry_now="Réessayer maintenant",
        mission_carry_on="Continuer",
        mission_stuck_no_progress=(
            "Mission Control a cessé de demander au responsable de continuer : {0} relances d'affilée n'ont "
            "terminé aucune étape. Envoyez des instructions, ou appuyez sur Continuer pour le laisser réessayer."
        ),
        mission_stuck_repeating=(
            "Mission Control a mis cette mission en pause : {0} {1} fois d'affilée, avec le même résultat "
            "à chaque fois. Envoyez des instructions, ou appuyez sur Continuer pour le laisser réessayer."
        ),
        mission_notify_decision="Votre approbation est requise",
        mission_notify_completed="Mission accomplie",
        mission_notify_replied="Le responsable a répondu",
        mission_notify_failed="Mission échouée",
        mission_notify_stuck="La mission semble bloquée",
        mission_steps_count="{0} étape(s) sur {1} terminée(s)",
        mission_failed_key=(
            "Le service d'IA a refusé la requête : sa clé d'API est absente, erronée ou n'a pas accès à "
            "ce modèle. Vérifiez la clé dans Paramètres › Backends IA, puis appuyez sur Réessayer."
        ),
        mission_failed_model=(
            "Le modèle d'IA est introuvable : il a peut-être été renommé ou retiré. Choisissez un autre "
            "modèle avec la roue dentée près de la zone de message, puis écrivez-moi."
        ),
        mission_failed_request=(
            "Le service d'IA n'a pas pu accepter la requête, souvent parce que la conversation est "
            "devenue trop longue pour le modèle. Choisissez un modèle avec un plus grand contexte, ou "
            "démarrez une nouvelle mission."
        ),
        mission_failed_rate=(
            "Le service d'IA limite la fréquence des requêtes. Attendez quelques minutes, puis appuyez "
            "sur Réessayer."
        ),
        mission_failed_network=(
            "Humbug n'a pas pu joindre le service d'IA. Vérifiez votre connexion Internet, puis appuyez "
            "sur Réessayer."
        ),
        mission_failed_server=(
            "Le service d'IA a rencontré un problème de son côté. Appuyez sur Réessayer dans quelques "
            "minutes."
        ),
        mission_failed_backend=(
            "Aucun service d'IA n'est configuré pour le fournisseur de ce modèle. Configurez-en un dans "
            "Paramètres › Backends IA, ou choisissez un autre modèle avec la roue dentée près de la "
            "zone de message."
        ),
        mission_failed_cut_short=(
            "Le service d'IA s'est arrêté avant d'avoir fini sa réponse. Appuyez sur Réessayer pour la "
            "redemander."
        ),
        mission_guide_title="Mission Control",
        mission_guide_dismiss="Compris",
        mission_guide_link="Comment fonctionne Mission Control ?",
        mission_status_out_of_tokens="Limite de jetons atteinte",
        mission_say_out_of_tokens="J'ai utilisé les jetons que vous m'avez accordés. Dites-moi comment continuer.",
        mission_notify_out_of_tokens="Mission arrivée à sa limite de jetons",
        mission_notify_file_unlocked="Un fichier est de nouveau libre",
        mission_activity_file_locked="En attente : {0} est réservé à « {1} »",
        mission_activity_file_unlocked="{0} est de nouveau libre",
        mission_decision_locked=(
            "{0} est en cours de modification par la mission « {1} ». Cette demande attend que "
            "cette mission se termine, soit arrêtée ou échoue."
        ),
        mission_decision_unlocked=(
            "{0} est de nouveau libre : la mission qui le modifiait est terminée. "
            "Approuvez pour continuer."
        ),
        mission_decision_locked_tip="Réservé jusqu'à la fin de l'autre mission",
        mission_token_limit_notice=(
            "Cette mission a atteint sa limite de jetons : {0} sur {1}. Son travail est en pause, et rien de "
            "plus n'est dépensé tant que vous n'avez pas choisi comment continuer."
        ),
        mission_token_limit_remove="Retirer la limite et continuer",
        mission_token_limit_add="Ajouter des jetons et continuer",
        mission_token_limit_amount="ex. 100k",
        mission_token_limit_amount_tip="Combien de jetons de plus la mission peut utiliser, par exemple 50000, 100k ou 1.5m",
        mission_tokens_of="{0} sur {1} jetons",
        mission_activity_token_limit_reached="Limite de {0} jetons atteinte ; mission en pause",
        mission_activity_token_limit_raised="Limite de jetons portée à {0}",
        mission_activity_token_limit_removed="Limite de jetons retirée",
        mission_token_limit_option="Limiter les jetons de cette mission",
        mission_option_chip_tokens="Limite {0} jetons",
        mission_intro_replay="Rejouer l'animation",
        mission_options_title="Options de la nouvelle mission",
        mission_options_ai_settings="Paramètres de l'IA…",
        mission_options_tip="Options et paramètres de l'IA",
        mission_option_chip_review="Revue du plan",
        mission_option_chip_level="Toujours ce niveau",
        mission_option_chip_off="Désactiver",
        mission_guide_subtitle="De votre idée à son exécution, en gardant la main.",
        mission_guide_footer="Supervision humaine · Collaboration en direct · Modifications réversibles",
        mission_guide_1_title="Définissez votre mission",
        mission_guide_1="Décrivez votre objectif. Votre responsable IA établit un plan et réunit les bons agents.",
        mission_guide_2_title="Suivez son déroulement",
        mission_guide_2="Suivez l'avancement en direct, surveillez les agents et échangez avec votre responsable IA.",
        mission_guide_3_title="Gardez le contrôle",
        mission_guide_3="Approuvez les actions sensibles et annulez les modifications de fichiers quand il le faut.",
        mission_run_again="Relancer",
        mission_archive="Archiver",
        mission_unarchive="Sortir de l'archive",
        mission_archived_count="Archivées ({0})",
        mission_search="Rechercher des missions",
        mission_search_none="Aucune mission ne correspond",
        mission_report_save_word="Enregistrer comme document Word…",
        mission_report_save_pdf="Enregistrer en PDF…",
        mission_report_copy_image="Copier comme image",
        mission_report_files="Dans ce rapport :",
        mission_report_open_file="Ouvrir {0}",
        mission_report_save_word_title="Enregistrer le rapport comme document Word",
        mission_report_word_filter="Documents Word (*.docx)",
        mission_report_save_pdf_title="Enregistrer le rapport en PDF",
        mission_report_pdf_filter="Documents PDF (*.pdf)",
        mission_report_save_failed="Le rapport n'a pas pu être enregistré : {0}",
        mission_files_title="Fichiers modifiés",
        mission_files_hint=(
            "Modifications faites pendant cette étape de la mission, depuis votre dernière demande de "
            "travail, par les outils de Humbug, telles que le journal des modifications les a enregistrées. "
            "Une commande lancée dans un terminal peut modifier des fichiers sans qu'ils soient listés."
        ),
        mission_files_undo_all="Tout annuler",
        mission_files_created="{0} créé(s)",
        mission_files_changed="{0} modifié(s)",
        mission_files_deleted="{0} supprimé(s)",
        mission_files_lines="+{0} −{1} lignes",
        mission_file_lines="{0} lignes ajoutées, {1} supprimées",
        mission_file_review="Voir les modifications",
        mission_file_review_tip="Comparer {0} avant cette mission avec sa version actuelle",
        mission_file_diff_show="Afficher les modifications ligne par ligne",
        mission_file_diff_gap="{0} lignes inchangées",
        mission_file_diff_more=(
            "{0} lignes supplémentaires ne sont pas affichées ici. Voir les modifications ouvre la "
            "comparaison complète."
        ),
        mission_file_diff_unavailable=(
            "Cette modification ne peut plus être affichée ligne par ligne : une version antérieure du "
            "fichier n’est plus conservée."
        ),
        mission_file_diff_empty="Aucune ligne modifiée.",
        mission_checks_option="Ajouter des vérifications de fin (facultatif)",
        mission_checks_placeholder=(
            "Une vérification par ligne, par exemple :\nnpm test réussit\nPOC/about.html est lié depuis "
            "le tableau de bord"
        ),
        mission_checks_explain=(
            "La mission n’est accomplie que lorsque le responsable indique que chaque vérification a "
            "réussi. Si l’une échoue, il est renvoyé la corriger, jusqu’à 3 fois."
        ),
        mission_checks_title="Vérifications de fin",
        mission_checks_run_again="Relancer",
        mission_checks_run_again_tip="Demander au responsable de relancer maintenant toutes les vérifications de fin",
        mission_checks_hint=(
            "Le responsable exécute chaque vérification et rapporte ce qu’il a constaté. Les commandes "
            "qu’il lance demandent toujours votre approbation."
        ),
        mission_checks_count="{0}/{1} réussies",
        mission_check_passed="Réussie",
        mission_check_failed="Échouée",
        mission_check_pending="Pas encore exécutée",
        mission_stuck_checks=(
            "Les vérifications de fin échouaient encore après {0} essais : Mission Control a cessé de "
            "renvoyer le responsable. Consultez les résultats, puis envoyez des instructions ou appuyez "
            "sur Continuer pour lui accorder {0} essais de plus."
        ),
        mission_activity_checks_requested="Le responsable doit relancer les {0} vérifications de fin",
        mission_activity_checks_passed="Les {0} vérifications de fin ont réussi",
        mission_activity_checks_failed="Vérifications de fin non réussies : {0}",
        mission_activity_files_undone="Vous avez annulé les modifications de {0} fichiers",
        mission_file_open="Ouvrir",
        mission_file_undo="Annuler",
        mission_file_open_tip="Ouvrir {0} dans un onglet d’éditeur",
        mission_file_undo_tip="Remettre {0} comme avant cette mission",
        mission_file_created="Créé",
        mission_file_modified="Modifié",
        mission_file_deleted="Supprimé",
        mission_file_times="{0} {1} fois",
        mission_file_undone="Annulé",
        mission_file_changed_since="Modifié depuis",
        mission_files_undo_title="Annuler des modifications",
        mission_files_undo_confirm="Remettre {0} comme il était avant que cette mission le modifie ?",
        mission_files_undo_all_confirm="Remettre chaque fichier listé ici comme il était avant cette étape ?",
        mission_files_undo_failed="Certaines modifications n'ont pas pu être annulées :\n{0}",
        mission_tokens_round="{0} pour cette étape",
        mission_tokens="{0} jetons",
        mission_tokens_detail="Entrée {0} · Sortie {1}. Comptés pendant que Humbug suivait la mission",
        mission_working_for="Au travail depuis {0}",
        mission_working_just_now="Vient de commencer",
        mission_started_at="Commencée {0}",
        mission_inbox_keys=(
            "Touches : A approuver · R rejeter · U pas sûr · N / P suivante et précédente · Maj+A "
            "approuve une demande destructrice"
        ),
        mission_remember_level="Démarrer chaque nouvelle mission à ce niveau",
        mission_remember_level_tip=(
            "Gardé pour ce projet. « Tout » n'est jamais gardé : il est choisi, et confirmé, pour "
            "chaque mission"
        ),
        mission_status_plan_ready="Plan prêt",
        mission_say_plan_ready="Voici mon plan. Je commence ?",
        mission_say_plan_edited="Vous avez modifié le plan. Dois-je continuer avec le plan modifié ?",
        mission_say_paused_edited="Vous avez modifié le plan. Je suivrai le plan modifié quand vous reprendrez.",
        mission_step_skipped="Ignorée",
        mission_step_skip="Ignorer",
        mission_step_unskip="Inclure",
        mission_step_move_tip="Faites glisser pour déplacer cette étape, ou appuyez sur Alt+Haut ou Alt+Bas",
        mission_plan_arrange_hint=(
            "Faites glisser les étapes qui n’ont pas commencé pour changer leur ordre, ou ignorez "
            "celles dont vous ne voulez pas. Le responsable suit le plan modifié quand le travail "
            "commence ou reprend."
        ),
        mission_plan_yes="Oui, commencer",
        mission_plan_no="Non",
        mission_composer_plan_change="Dites au responsable ce qu’il faut changer dans le plan… ({key} pour envoyer)",
        mission_activity_plan_approved_edited="Vous avez approuvé le plan avec vos modifications",
        mission_activity_plan_approved="Vous avez approuvé le plan",
        mission_start_work="Lancer le travail",
        mission_plan_ready_notice=(
            "Votre responsable a rédigé un plan et vous attend. Parcourez-le ci-dessous, puis lancez le "
            "travail, ou dites au responsable ce qu'il faut changer dans la zone en bas."
        ),
        mission_review_plan_option="Me laisser revoir le plan avant le début du travail",
        mission_review_plan_tip=(
            "Le responsable rédige son plan, puis attend que vous le lanciez, afin que rien ne soit fait "
            "avant que vous ayez vu ce qui le sera"
        ),
        mission_notify_plan_ready="Plan prêt à être revu",
        mission_templates_label="Vos modèles",
        mission_template_save="Enregistrer ce que vous avez saisi comme modèle",
        mission_template_save_tip="Garder cette demande, pour en relancer des missions",
        mission_template_delete="Supprimer le modèle « {0} »",
        mission_template_name_title="Enregistrer comme modèle",
        mission_template_name_prompt="Nommez ce modèle :",
        mission_report_copy="Copier le rapport",
        mission_report_copied="Copié",
        mission_report_show_steps="Afficher les étapes",
        mission_report_hide_steps="Masquer les étapes",
        mission_report_show_activity="Afficher ce qui s'est passé",
        mission_report_hide_activity="Masquer ce qui s'est passé",
        mission_plan_filter_all="Toutes",
        mission_inbox_clear="Rien en attente",
        mission_activity_tool_read="{0} a lu {1}",
        mission_activity_tool_wrote="{0} a écrit {1}",
        mission_activity_tool_deleted="{0} a supprimé {1}",
        mission_activity_tool_files="{0} a travaillé sur des fichiers",
        mission_activity_tool_edited="{0} a modifié {1}",
        mission_activity_tool_delegated="{0} a confié du travail à un assistant",
        mission_activity_tool_ran="{0} a exécuté {1}",
        mission_activity_tool_web="{0} a fait une recherche sur le web",
        mission_recovery_notice=(
            "Le service d'IA est injoignable. Mission Control renverra la requête de lui-même à {0} "
            "(essai {1} sur {2}), ou appuyez sur Réessayer maintenant."
        ),
        mission_report_stats="Étapes terminées : {0} sur {1}  ·  Agents dans l'équipe : {2}",
        mission_follow_up="Poser une question de suivi",
        mission_next_steps="Et ensuite ?",
        mission_next_step_tooltip="Demander au responsable de faire ceci ensuite",
        mission_activity_reversible_approved="{0} approuvé — enregistré dans le journal",
        mission_activity_everything_approved="{0} approuvé — l'approbation automatique est réglée sur Tout",
        mission_activity_user_message="Vous, à {0} : « {1} »",
        mission_say_waiting_helpers="J'attends que {0} termine et me fasse son rapport…",
        mission_read_more="En savoir plus",
        mission_activity_open_tip="Cliquez pour voir ce qui s'est passé",
        mission_attention="{0} demande(s) attendent votre décision",
        mission_review_now="Examiner",
        mission_more_actions="Plus d'actions",
        mission_agents_show_list="Afficher en liste",
        mission_agents_hide_list="Masquer la liste",
        mission_auto_approve_off_note=(
            "Toute action qui modifie des fichiers, exécute des "
            "commandes ou envoie des données vous attend."
        ),
        mission_auto_approve_safe_note=(
            "Les modifications journalisées et les demandes sûres passent "
            "; tout ce qui est destructif vous attend."
        ),
        mission_auto_approve_all_note=(
            "L'équipe travaille de bout en bout sans s'arrêter ; "
            "rien n'attend votre approbation."
        ),
        mission_waiting_elsewhere="« {0} » attend votre décision",
        mission_waiting_elsewhere_many="{0} autres missions attendent vos décisions",
        mission_go_to_waiting="Y aller"
    )
