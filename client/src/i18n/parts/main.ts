/**
 * The French and Arabic for the English text of the window's main, keyed by the English.
 */
export const PART: Record<string, [french: string, arabic: string]> = {
  // main.ts
  "Files": ["Fichiers", "الملفات"],
  "New Folder": ["Nouveau dossier", "مجلد جديد"],
  "New File": ["Nouveau fichier", "ملف جديد"],
  "Conversations": ["Conversations", "المحادثات"],
  "New Conversation": ["Nouvelle conversation", "محادثة جديدة"],
  "Preview": ["Aperçu", "معاينة"],
  "Version Control": ["Contrôle de version", "التحكم في الإصدارات"],
  "Journal": ["Journal", "السجل"],
  "Trash": ["Corbeille", "سلة المهملات"],
  "Search": ["Rechercher", "بحث"],
  "Sidebar panels": ["Panneaux de la barre latérale", "لوحات الشريط الجانبي"],
  "Settings": ["Paramètres", "الإعدادات"],
  "Tab Overview": ["Vue d'ensemble des onglets", "نظرة عامة على التبويبات"],
  "Tab Carousel": ["Carrousel d'onglets", "دوّار التبويبات"],
  "Resize the sidebar": ["Redimensionner la barre latérale", "تغيير حجم الشريط الجانبي"],
  "Settings saved.": ["Paramètres enregistrés.", "تم حفظ الإعدادات."],
  "{title} — Waiting for approval": ["{title} — En attente d'approbation", "{title} — في انتظار الموافقة"],
  "{title} — Responding": ["{title} — Réponse en cours", "{title} — جارٍ الرد"],
  "Open Conversation…": ["Ouvrir conversation…", "فتح محادثة…"],
  "Conversation Settings…": ["Paramètres de conversation…", "إعدادات المحادثة…"],
  "Show Conversations": ["Afficher les conversations", "عرض المحادثات"],
  "Token Usage": ["Utilisation des tokens", "استخدام الرموز"],
  "Read-only": ["Lecture seule", "للقراءة فقط"],
  "Unsaved changes": ["Modifications non enregistrées", "تغييرات غير محفوظة"],
  "A platform for humans and AI to work together.": [
    "Une plateforme où humains et IA travaillent ensemble.",
    "منصة يعمل فيها البشر والذكاء الاصطناعي معًا.",
  ],
  "Close": ["Fermer", "إغلاق"],
  "About Humbug": ["À propos de Humbug", "حول هامبج"],
  "Save as (a path in the mindspace):": [
    "Enregistrer sous (un chemin dans l'espace mental) :",
    "حفظ باسم (مسار داخل المساحة الذهنية):",
  ],
  "Save": ["Enregistrer", "حفظ"],
  "Move to Column on the Left": ["Déplacer vers la colonne de gauche", "نقل إلى العمود الأيسر"],
  "Move to Column on the Right": ["Déplacer vers la colonne de droite", "نقل إلى العمود الأيمن"],
  "Move to New Column": ["Déplacer vers une nouvelle colonne", "نقل إلى عمود جديد"],
  "Keep Open": ["Garder ouvert", "إبقاء مفتوحًا"],
  "Loading…": ["Chargement…", "جارٍ التحميل…"],
  "This window cannot show {kind} tabs yet.": [
    "Cette fenêtre ne peut pas encore afficher les onglets {kind}.",
    "لا يمكن لهذه النافذة عرض تبويبات {kind} بعد.",
  ],
  "Preview: opening another file replaces it": [
    "Aperçu : ouvrir un autre fichier le remplace",
    "معاينة: فتح ملف آخر يحل محله",
  ],
  "Close {title} (unsaved changes)": ["Fermer {title} (modifications non enregistrées)", "إغلاق {title} (تغييرات غير محفوظة)"],
  "Close {title}": ["Fermer {title}", "إغلاق {title}"],
  "No tabs are open. Start with one of these:": [
    "Aucun onglet n'est ouvert. Commencez par l'une de ces actions :",
    "لا توجد تبويبات مفتوحة. ابدأ بأحد هذه الخيارات:",
  ],
  "Resize columns {first} and {second}": [
    "Redimensionner les colonnes {first} et {second}",
    "تغيير حجم العمودين {first} و{second}",
  ],
  "Connecting to Humbug…": ["Connexion à Humbug…", "جارٍ الاتصال بـ Humbug…"],
  "Delete the empty folder \"{name}\"? It moves to the trash, and the Trash panel can restore it.": [
    "Supprimer le dossier vide \"{name}\" ? Il est déplacé vers la corbeille, et le panneau Corbeille peut le restaurer.",
    "هل تريد حذف المجلد الفارغ \"{name}\"؟ يُنقل إلى سلة المهملات، ويمكن استعادته من لوحة سلة المهملات.",
  ],
  "Delete the conversation \"{name}\"? It moves to the trash, and the Trash panel can restore it. Its tab closes if it is open.": [
    "Supprimer la conversation \"{name}\" ? Elle est déplacée vers la corbeille, et le panneau Corbeille peut la restaurer. Son onglet se ferme s'il est ouvert.",
    "هل تريد حذف المحادثة \"{name}\"؟ تُنقل إلى سلة المهملات، ويمكن استعادتها من لوحة سلة المهملات. يُغلق تبويبها إن كان مفتوحًا.",
  ],
  "These conversations delegated from it go too: {names}.": [
    "Ces conversations déléguées depuis celle-ci sont aussi supprimées : {names}.",
    "تُحذف معها أيضًا هذه المحادثات المفوَّضة منها: {names}.",
  ],
  "These stay, as they were also delegated from another: {names}.": [
    "Celles-ci restent, car elles ont aussi été déléguées depuis une autre : {names}.",
    "تبقى هذه المحادثات، لأنها فُوِّضت أيضًا من محادثة أخرى: {names}.",
  ],
  "Delete": ["Supprimer", "حذف"],
  "Cancel": ["Annuler", "إلغاء"],
  "{count} change|{count} changes": [
    "{count} modification|{count} modifications",
    "تغيير واحد|تغييران|{count} تغييرات|{count} تغييرًا",
  ],
  "Revert {path}? This undoes {changes} made together.": [
    "Annuler la modification de {path} ? Cela annule les modifications faites ensemble ({changes}).",
    "هل تريد التراجع عن {path}؟ سيؤدي هذا إلى التراجع عن التغييرات التي أُجريت معًا ({changes}).",
  ],
  "Revert": ["Annuler la modification", "تراجع"],
  "Restore every file to how it was just after this change to {path}? This undoes the {changes} made since.": [
    "Rétablir chaque fichier tel qu'il était juste après cette modification de {path} ? Cela annule les modifications faites depuis ({changes}).",
    "هل تريد إعادة كل ملف إلى ما كان عليه بعد هذا التغيير على {path} مباشرةً؟ سيؤدي هذا إلى التراجع عن التغييرات التي أُجريت منذ ذلك الحين ({changes}).",
  ],
  "Restore": ["Restaurer", "استعادة"],
  "Forget this change to {path} and every change before it ({changes})? Those changes can no longer be reverted, and any content held only by the journal is deleted. This cannot be undone.": [
    "Oublier cette modification de {path} et toutes les précédentes ({changes}) ? Ces modifications ne pourront plus être annulées, et tout contenu détenu uniquement par le journal sera supprimé. Cette action est irréversible.",
    "هل تريد نسيان هذا التغيير على {path} وكل تغيير قبله ({changes})؟ لن يكون بالإمكان التراجع عن هذه التغييرات، وسيُحذف أي محتوى يحتفظ به السجل وحده. لا يمكن التراجع عن هذا الإجراء.",
  ],
  "Forget": ["Oublier", "نسيان"],
  "Forget every recorded change ({changes})? Those changes can no longer be reverted, and any content held only by the journal is deleted. This cannot be undone.": [
    "Oublier toutes les modifications enregistrées ({changes}) ? Ces modifications ne pourront plus être annulées, et tout contenu détenu uniquement par le journal sera supprimé. Cette action est irréversible.",
    "هل تريد نسيان كل التغييرات المسجلة ({changes})؟ لن يكون بالإمكان التراجع عن هذه التغييرات، وسيُحذف أي محتوى يحتفظ به السجل وحده. لا يمكن التراجع عن هذا الإجراء.",
  ],
  "{path} already exists. Replace it?": ["{path} existe déjà. Le remplacer ?", "{path} موجود بالفعل. هل تريد استبداله؟"],
  "Replace": ["Remplacer", "استبدال"],
  "Delete the empty folder \"{name}\"? The deletion is recorded in the journal, so the Journal panel can undo it.": [
    "Supprimer le dossier vide \"{name}\" ? La suppression est enregistrée dans le journal, et le panneau Journal peut l'annuler.",
    "هل تريد حذف المجلد الفارغ \"{name}\"؟ يُسجَّل الحذف في السجل، لذا يمكن التراجع عنه من لوحة السجل.",
  ],
  "Delete the file \"{name}\"? Its tab closes, without saving, if it is open. The deletion is recorded in the journal, so the Journal panel can undo it.": [
    "Supprimer le fichier \"{name}\" ? Son onglet se ferme sans enregistrer s'il est ouvert. La suppression est enregistrée dans le journal, et le panneau Journal peut l'annuler.",
    "هل تريد حذف الملف \"{name}\"؟ يُغلق تبويبه دون حفظ إن كان مفتوحًا. يُسجَّل الحذف في السجل، لذا يمكن التراجع عنه من لوحة السجل.",
  ],
  "You are changing the file extension from '{from}' to '{to}'. Rename anyway?": [
    "Vous modifiez l'extension de fichier de '{from}' en '{to}'. Renommer quand même ?",
    "أنت تغير امتداد الملف من '{from}' إلى '{to}'. هل تريد إعادة التسمية على أي حال؟",
  ],
  "none": ["aucune", "بلا"],
  "Rename": ["Renommer", "إعادة التسمية"],
  "Quit Humbug?": ["Quitter Humbug ?", "هل تريد الخروج من هامبج؟"],
  "Unsaved changes: {names}.": ["Modifications non enregistrées : {names}.", "تغييرات غير محفوظة: {names}."],
  "Still responding, and will be stopped: {names}.": [
    "Réponse encore en cours, qui sera arrêtée : {names}.",
    "لا تزال تردّ، وسيتم إيقافها: {names}.",
  ],
  "Save and Quit": ["Enregistrer et quitter", "حفظ وخروج"],
  "Quit Without Saving": ["Quitter sans enregistrer", "خروج دون حفظ"],
  "Quit": ["Quitter", "خروج"],
  "Delete everything in the trash forever? This cannot be undone.": [
    "Supprimer définitivement tout le contenu de la corbeille ? Cette action est irréversible.",
    "هل تريد حذف كل ما في سلة المهملات نهائيًا؟ لا يمكن التراجع عن هذا الإجراء.",
  ],
  "Delete {title} forever? This cannot be undone.": [
    "Supprimer définitivement {title} ? Cette action est irréversible.",
    "هل تريد حذف {title} نهائيًا؟ لا يمكن التراجع عن هذا الإجراء.",
  ],
  "Empty Trash": ["Vider la corbeille", "إفراغ سلة المهملات"],
  "Delete Forever": ["Supprimer définitivement", "حذف نهائي"],
  "{path} is not a mindspace yet. Make it one? Humbug will add a .humbug folder to it.": [
    "{path} n'est pas encore un espace mental. En faire un ? Humbug y ajoutera un dossier .humbug.",
    "{path} ليس مساحة ذهنية بعد. هل تريد جعله مساحة ذهنية؟ سيضيف Humbug إليه مجلد .humbug.",
  ],
  "Make It a Mindspace": ["En faire un espace mental", "جعله مساحة ذهنية"],
  "Humbug has stopped. Close this window and run python -m ui to start it again.": [
    "Humbug s'est arrêté. Fermez cette fenêtre et lancez python -m ui pour le redémarrer.",
    "توقف Humbug. أغلق هذه النافذة وشغّل python -m ui لتشغيله من جديد.",
  ],
  "This window was not started by Humbug. Run python -m ui to open it.": [
    "Cette fenêtre n'a pas été lancée par Humbug. Lancez python -m ui pour l'ouvrir.",
    "لم يشغّل Humbug هذه النافذة. شغّل python -m ui لفتحها.",
  ],
  "Scroll the tabs back": ["Faire défiler les onglets vers l'arrière", "تمرير التبويبات إلى الخلف"],
  "Scroll the tabs forward": ["Faire défiler les onglets vers l'avant", "تمرير التبويبات إلى الأمام"],

  // Moving in the Files panel, and attaching a large file
  "Are you sure you want to move the file '{name}'?": [
    "Êtes-vous sûr de vouloir déplacer le fichier '{name}' ?",
    "هل أنت متأكد من أنك تريد نقل الملف '{name}'؟",
  ],
  "Are you sure you want to move the folder '{name}'?": [
    "Êtes-vous sûr de vouloir déplacer le dossier '{name}' ?",
    "هل أنت متأكد من أنك تريد نقل المجلد '{name}'؟",
  ],
  "From:": ["De :", "من:"],
  "To:": ["Vers :", "إلى:"],
  "Move": ["Déplacer", "نقل"],
  "Attach": ["Joindre", "إرفاق"],
  "'{name}' is {size}KB, which exceeds the recommended 100KB limit. Large files may use a lot of context window. Attach anyway?": [
    "'{name}' fait {size}Ko, ce qui dépasse la limite recommandée de 100Ko. Les fichiers volumineux peuvent utiliser beaucoup de fenêtre de contexte. Joindre quand même ?",
    "'{name}' حجمه {size}كيلوبايت، وهو يتجاوز الحد الموصى به البالغ 100 كيلوبايت. قد تستهلك الملفات الكبيرة جزءاً كبيراً من نافذة السياق. هل تريد الإرفاق على أي حال؟",
  ],

  // Tabs: their menu, the list of a column's tabs, and the path above a file's tab
  "Copy Path": ["Copier le chemin", "نسخ المسار"],
  "Reveal in Files": ["Afficher dans Fichiers", "إظهار في الملفات"],
  "Close Others": ["Fermer les autres", "إغلاق الأخرى"],
  "Close Tabs to the Right": ["Fermer les onglets à droite", "إغلاق التبويبات التالية"],
  "Show all tabs": ["Afficher tous les onglets", "عرض كل التبويبات"],
  "Path": ["Chemin", "المسار"],

  // Focus mode, the keyboard shortcuts sheet and the status bar
  "Focus mode. Press {key} to leave it.": ["Mode concentration. Appuyez sur {key} pour le quitter.", "وضع التركيز. اضغط {key} للخروج منه."],
  "Keyboard Shortcuts": ["Raccourcis clavier", "اختصارات لوحة المفاتيح"],
  "Search shortcuts": ["Rechercher un raccourci", "البحث في الاختصارات"],
  "No shortcut matches.": ["Aucun raccourci ne correspond.", "لا يوجد اختصار مطابق."],
  "Show the uncommitted changes": ["Afficher les modifications non validées", "عرض التغييرات غير المُثبَّتة"],
  "Delete this prompt and the {count} message after it? This cannot be undone.|Delete this prompt and the {count} messages after it? This cannot be undone.": [
    "Supprimer ce prompt et le message qui suit ? Cette action est irréversible.|Supprimer ce prompt et les {count} messages qui suivent ? Cette action est irréversible.",
    "حذف هذا المحث والرسالة التي تليه؟ لا يمكن التراجع عن ذلك.|حذف هذا المحث والرسالتين اللتين تليانه؟ لا يمكن التراجع عن ذلك.|حذف هذا المحث و{count} رسائل تليه؟ لا يمكن التراجع عن ذلك.|حذف هذا المحث و{count} رسالة تليه؟ لا يمكن التراجع عن ذلك.",
  ],
  "Asking again replaces this reply and the {count} message after it. Ask again?|Asking again replaces this reply and the {count} messages after it. Ask again?": [
    "Redemander remplace cette réponse et le message qui suit. Redemander ?|Redemander remplace cette réponse et les {count} messages qui suivent. Redemander ?",
    "الطلب مجددًا يستبدل هذا الرد والرسالة التي تليه. هل تطلب مجددًا؟|الطلب مجددًا يستبدل هذا الرد والرسالتين اللتين تليانه. هل تطلب مجددًا؟|الطلب مجددًا يستبدل هذا الرد و{count} رسائل تليه. هل تطلب مجددًا؟|الطلب مجددًا يستبدل هذا الرد و{count} رسالة تليه. هل تطلب مجددًا؟",
  ],
};
