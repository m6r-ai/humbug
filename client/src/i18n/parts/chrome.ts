/**
 * The French and Arabic for the English text of the window's chrome, keyed by the English.
 */
export const PART: Record<string, [french: string, arabic: string]> = {
  // workbench/title-bar.ts
  "Go Back": ["Précédent", "رجوع"],
  "Go Forward": ["Suivant", "تقدّم"],
  "Quick Switcher": ["Sélecteur rapide", "التبديل السريع"],
  "New Conversation": ["Nouvelle conversation", "محادثة جديدة"],
  "Conversation Commands": ["Commandes de conversation", "أوامر المحادثة"],
  "Title bar": ["Barre de titre", "شريط العنوان"],
  "Search {name}": ["Rechercher dans {name}", "بحث في {name}"],
  "{count} responding|{count} responding": [
    "{count} en cours de réponse|{count} en cours de réponse",
    "محادثة واحدة تستجيب|محادثتان تستجيبان|{count} محادثات تستجيب|{count} محادثة تستجيب",
  ],
  "{count} waiting for approval|{count} waiting for approval": [
    "{count} en attente d'approbation|{count} en attente d'approbation",
    "محادثة واحدة بانتظار الموافقة|محادثتان بانتظار الموافقة|{count} محادثات بانتظار الموافقة|{count} محادثة بانتظار الموافقة",
  ],
  "Conversations at work: {responding}, {waiting}": [
    "Conversations en cours : {responding}, {waiting}",
    "محادثات قيد العمل: {responding}، {waiting}",
  ],
  "Conversations at work: {list}": ["Conversations en cours : {list}", "محادثات قيد العمل: {list}"],

  // workbench/status-bar.ts
  "Status": ["État", "الحالة"],

  // tab-views.ts
  "View": ["Affichage", "عرض"],
  "Overview": ["Vue d'ensemble", "نظرة عامة"],
  "Carousel": ["Carrousel", "دوّار"],
  "Open tabs": ["Onglets ouverts", "التبويبات المفتوحة"],
  "Open Tabs": ["Onglets ouverts", "التبويبات المفتوحة"],
  "Enter to open · Delete or drag up to close · Esc to go back": [
    "Enter pour ouvrir · Delete ou glisser vers le haut pour fermer · Esc pour revenir",
    "Enter للفتح · Delete أو السحب للأعلى للإغلاق · Esc للرجوع",
  ],
  "{count} tab|{count} tabs": ["{count} onglet|{count} onglets", "تبويب واحد|تبويبان|{count} تبويبات|{count} تبويبًا"],
  "Show {title}": ["Afficher {title}", "عرض {title}"],
  "Close {title}": ["Fermer {title}", "إغلاق {title}"],
  "{title}, unsaved changes": ["{title}, modifications non enregistrées", "{title}، تغييرات غير محفوظة"],
  "Unsaved changes": ["Modifications non enregistrées", "تغييرات غير محفوظة"],

  // panels.ts
  "Today": ["Aujourd'hui", "اليوم"],
  "Earlier": ["Plus tôt", "في وقت سابق"],
  "You": ["Vous", "أنت"],
  "AI": ["IA", "الذكاء الاصطناعي"],
  "Detected": ["Détecté", "مُكتشَف"],
  "Just now": ["À l'instant", "الآن"],
  "{minutes}m ago": ["il y a {minutes} min", "منذ {minutes} د"],
  "{hours}h ago": ["il y a {hours} h", "منذ {hours} س"],
  "{days}d ago": ["il y a {days} j", "منذ {days} ي"],

  // confirm.ts
  "Delete": ["Supprimer", "حذف"],
  "Discard": ["Abandonner", "تجاهل"],
  "Empty Trash": ["Vider la corbeille", "إفراغ سلة المهملات"],
  "Stop and Close": ["Arrêter et fermer", "إيقاف وإغلاق"],
  "Replace": ["Remplacer", "استبدال"],
  "Revert": ["Annuler la modification", "تراجع"],
  "Quit Without Saving": ["Quitter sans enregistrer", "خروج دون حفظ"],
  "Cancel": ["Annuler", "إلغاء"],
  "{title} has unsaved changes. Save them before closing?": [
    "{title} contient des modifications non enregistrées. Les enregistrer avant de fermer ?",
    "يحتوي {title} على تغييرات غير محفوظة. هل تريد حفظها قبل الإغلاق؟",
  ],
  "Save": ["Enregistrer", "حفظ"],
  "Don't Save": ["Ne pas enregistrer", "عدم الحفظ"],
  "{title} is still responding. Stop it and close the tab?": [
    "{title} est encore en train de répondre. L'arrêter et fermer l'onglet ?",
    "لا يزال {title} يستجيب. هل تريد إيقافه وإغلاق التبويب؟",
  ],

  // find-bar.ts
  "Find": ["Rechercher", "بحث"],
  "Match case": ["Respecter la casse", "مطابقة الحالة"],
  "Whole word": ["Mot entier", "مطابقة الكلمة كاملة"],
  "Regular expression": ["Expression régulière", "تعبير نمطي"],
  "Previous match": ["Résultat précédent", "النتيجة السابقة"],
  "Next match": ["Résultat suivant", "النتيجة التالية"],
  "Close": ["Fermer", "إغلاق"],
  "Invalid": ["Non valide", "غير صالح"],
  "{count} found|{count} found": ["{count} trouvé|{count} trouvés", "نتيجة واحدة|نتيجتان|{count} نتائج|{count} نتيجة"],
  "{current} of {total}": ["{current} sur {total}", "{current} من {total}"],
  "No matches": ["Aucun résultat", "لا توجد نتائج"],

  // find.ts
  "Not a regular expression: {error}": ["Expression régulière non valide : {error}", "ليس تعبيرًا نمطيًا صالحًا: {error}"],
  "This would match nothing at every position": [
    "Correspondrait à une chaîne vide à chaque position",
    "سيطابق نصًا فارغًا في كل موضع",
  ],

  // quick-switcher.ts
  "Search files, conversations, and open tabs...": [
    "Rechercher fichiers, conversations et onglets ouverts...",
    "ابحث في الملفات والمحادثات والتبويبات المفتوحة...",
  ],
  "Choose a file to open...": ["Choisir un fichier à ouvrir...", "اختر ملفًا لفتحه..."],
  "Choose a file to see its uncommitted changes...": [
    "Choisir un fichier pour voir ses modifications non validées...",
    "اختر ملفًا لعرض تغييراته غير المُودَعة...",
  ],

  // picker.ts
  "Open a Mindspace": ["Ouvrir un espace mental", "فتح مساحة ذهنية"],
  "A mindspace is a folder Humbug works in. Choose one you have used, find one below, or type a folder's path. A folder that is not a mindspace yet can be made one.": [
    "Un espace mental est un dossier dans lequel Humbug travaille. Choisissez-en un que vous avez déjà utilisé, trouvez-en un ci-dessous ou saisissez le chemin d'un dossier. Un dossier qui n'est pas encore un espace mental peut le devenir.",
    "المساحة الذهنية مجلد يعمل فيه هامبج. اختر مساحة استخدمتها من قبل، أو ابحث عن واحدة أدناه، أو اكتب مسار مجلد. ويمكن جعل المجلد الذي ليس مساحة ذهنية بعدُ مساحةً ذهنية.",
  ],
  "Folder path, such as ~/projects/notes": ["Chemin du dossier, par exemple ~/projects/notes", "مسار المجلد، مثل ~/projects/notes"],
  "Folder path": ["Chemin du dossier", "مسار المجلد"],
  "Open": ["Ouvrir", "فتح"],
  "Recent": ["Récents", "الأخيرة"],
  "Browse": ["Parcourir", "استعراض"],
  "↑ Up": ["↑ Remonter", "↑ للأعلى"],
  "Open This Folder": ["Ouvrir ce dossier", "فتح هذا المجلد"],
  "Settings": ["Paramètres", "الإعدادات"],
  "Open in a New Window": ["Ouvrir dans une nouvelle fenêtre", "فتح في نافذة جديدة"],
  "No mindspaces opened recently.": ["Aucun espace mental ouvert récemment.", "لم تُفتح أي مساحة ذهنية مؤخرًا."],
  "Open This Mindspace": ["Ouvrir cet espace mental", "فتح هذه المساحة الذهنية"],
  "Open {path}": ["Ouvrir {path}", "فتح {path}"],
  "Look inside {path}": ["Voir le contenu de {path}", "عرض محتويات {path}"],
  "mindspace": ["espace mental", "مساحة ذهنية"],

  // ui/notifications.ts
  "Dismiss": ["Ignorer", "تجاهل"],
  "Browse…": ["Parcourir…", "استعراض…"],
  "A tool call is waiting for your approval.": ["Un appel d’outil attend votre approbation.", "استدعاء أداة ينتظر موافقتك."],
  "The reply is ready.": ["La réponse est prête.", "الرد جاهز."],
  "Open or create a mindspace": ["Ouvrir ou créer un espace mental", "فتح مساحة ذهنية أو إنشاؤها"],
  "Welcome to Humbug": ["Bienvenue dans Humbug", "مرحباً بك في Humbug"],
  "Humbug helps you collaborate with AI on your projects — chat, edit files, run terminals, and review changes, all in one workspace. Let's take a quick tour.": [
    "Humbug vous aide à collaborer avec l'IA sur vos projets — discutez, modifiez des fichiers, exécutez des terminaux et examinez les modifications, le tout dans un seul espace de travail. Faisons une visite rapide.",
    "يساعدك Humbug على التعاون مع الذكاء الاصطناعي في مشاريعك — الدردشة، وتعديل الملفات، وتشغيل الطرفيات، ومراجعة التغييرات، كل ذلك في مساحة عمل واحدة. لنأخذ جولة سريعة.",
  ],
  "Start Here": ["Commencez ici", "ابدأ من هنا"],
  "Click here to create or open a mindspace — your project workspace in Humbug.": [
    "Cliquez ici pour créer ou ouvrir un espace mental — votre espace de travail de projet dans Humbug.",
    "انقر هنا لإنشاء أو فتح مساحة ذهنية — مساحة عمل مشروعك في Humbug.",
  ],
  "Open a Conversation": ["Ouvrir une conversation", "فتح محادثة"],
  "Open your conversations here — use + to start a new one, or the folder icon to organize them.": [
    "Ouvrez vos conversations ici — utilisez + pour en commencer une nouvelle, ou l'icône de dossier pour les organiser.",
    "افتح محادثاتك هنا — استخدم + لبدء محادثة جديدة، أو أيقونة المجلد لتنظيمها.",
  ],
  "Your Workspace": ["Votre espace de travail", "مساحة عملك"],
  "Conversations and other tabs open here. This is where you'll do most of your work.": [
    "Les conversations et autres onglets s'ouvrent ici. C'est ici que vous ferez l'essentiel de votre travail.",
    "تُفتح المحادثات وعلامات التبويب الأخرى هنا. هذا هو المكان الذي ستقوم فيه بمعظم عملك.",
  ],
  "Send a Message": ["Envoyer un message", "إرسال رسالة"],
  "Type a message and press Send (or {key}) to talk with the AI.": [
    "Tapez un message et appuyez sur Envoyer (ou {key}) pour discuter avec l'IA.",
    "اكتب رسالة واضغط على إرسال (أو {key}) للتحدث مع الذكاء الاصطناعي.",
  ],
  "Conversation History": ["Historique de la conversation", "سجل المحادثة"],
  "AI responses and your conversation history appear here as you chat.": [
    "Les réponses de l'IA et l'historique de votre conversation apparaissent ici au fil de la discussion.",
    "تظهر ردود الذكاء الاصطناعي وسجل محادثتك هنا أثناء الدردشة.",
  ],
  "Navigation": ["Navigation", "التنقل"],
  "Switch between Conversations, Files, Search, Preview, and more using this sidebar.": [
    "Passez d'un panneau à l'autre (Conversations, Fichiers, Recherche, Aperçu, etc.) grâce à cette barre latérale.",
    "بدّل بين المحادثات والملفات والبحث والمعاينة والمزيد باستخدام هذا الشريط الجانبي.",
  ],
  "Settings & Help": ["Paramètres et aide", "الإعدادات والمساعدة"],
  "Open Settings here anytime. You can restart this tour from Humbug → Take a Tour.": [
    "Ouvrez les Paramètres ici à tout moment. Vous pouvez relancer cette visite depuis Humbug → Faire une visite guidée.",
    "افتح الإعدادات هنا في أي وقت. يمكنك إعادة تشغيل هذه الجولة من Humbug ← أخذ جولة.",
  ],
  "Start Using Humbug": ["Commencer à utiliser Humbug", "ابدأ استخدام Humbug"],
  "Next": ["Suivant", "التالي"],
  "Back": ["Précédent", "رجوع"],
  "Step {current} of {total}": ["Étape {current} sur {total}", "الخطوة {current} من {total}"],
  "Skip Tour": ["Ignorer la visite", "تخطي الجولة"],
};
