/**
 * The French and Arabic for the English text of the window's content, keyed by the English.
 */
export const PART: Record<string, [french: string, arabic: string]> = {
  // conversation.ts
  "Prompt from {name}": ["Demande de {name}", "طلب من {name}"],
  "You": ["Vous", "أنت"],
  "You (queued)": ["Vous (en attente)", "أنت (قيد الانتظار)"],
  "AI": ["IA", "الذكاء الاصطناعي"],
  "{model} reasoning": ["Raisonnement de {model}", "تفكير {model}"],
  "Reasoning": ["Raisonnement", "التفكير"],
  "Tool call": ["Appel d'outil", "استدعاء الأداة"],
  "Tool result": ["Résultat de l'outil", "نتيجة الأداة"],
  "Error": ["Erreur", "خطأ"],
  "{name} wants to make a change that cannot be undone": [
    "{name} veut effectuer une modification irréversible",
    "يريد {name} إجراء تغيير لا يمكن التراجع عنه",
  ],
  "{name} needs your approval": ["{name} a besoin de votre approbation", "يحتاج {name} إلى موافقتك"],
  "Ask anything, or describe what you want done": [
    "Posez une question, ou décrivez ce que vous voulez faire",
    "اسأل عن أي شيء، أو صف ما تريد إنجازه",
  ],
  "Send": ["Envoyer", "إرسال"],
  "Stop": ["Arrêter", "إيقاف"],
  "Settings": ["Paramètres", "الإعدادات"],
  "{key} to send": ["{key} pour envoyer", "{key} للإرسال"],
  "Conversation Settings": ["Paramètres de conversation", "إعدادات المحادثة"],
  "Queue": ["Mettre en attente", "إضافة إلى قائمة الانتظار"],
  "A tool is waiting for {count} second.|A tool is waiting for {count} seconds.": [
    "Un outil attend pendant {count} seconde.|Un outil attend pendant {count} secondes.",
    "تنتظر أداة لمدة ثانية واحدة.|تنتظر أداة لمدة ثانيتين.|تنتظر أداة لمدة {count} ثوانٍ.|تنتظر أداة لمدة {count} ثانية.",
  ],
  "Stop waiting": ["Arrêter l'attente", "إيقاف الانتظار"],
  "The request failed.": ["La requête a échoué.", "فشل الطلب."],
  "Retry": ["Réessayer", "إعادة المحاولة"],
  "Working…": ["En cours…", "جارٍ العمل…"],
  "Approve": ["Approuver", "موافقة"],
  "Reject": ["Rejeter", "رفض"],
  "I'm not sure": ["Je ne suis pas sûr", "لست متأكدًا"],
  "Approve all file changes this turn": [
    "Approuver toutes les modifications de fichiers pour ce tour",
    "الموافقة على كل تغييرات الملفات في هذا الدور",
  ],
  "To say why you are rejecting it, write the reason in the prompt box before pressing Reject.": [
    "Pour expliquer votre refus, écrivez la raison dans la zone de saisie avant d'appuyer sur Rejeter.",
    "لتوضيح سبب الرفض، اكتب السبب في مربع الإدخال قبل الضغط على رفض.",
  ],

  // diff-pane.ts
  "No changes": ["Aucune modification", "لا توجد تغييرات"],
  "{count} change|{count} changes": [
    "{count} modification|{count} modifications",
    "تغيير واحد|تغييران|{count} تغييرات|{count} تغييرًا",
  ],
  "Previous change": ["Modification précédente", "التغيير السابق"],
  "Next change": ["Modification suivante", "التغيير التالي"],
  "Diff": ["Diff", "الفروق"],
  "Inline": ["En ligne", "متسلسل"],
  "Hide unchanged": ["Masquer les parties inchangées", "إخفاء الأجزاء غير المتغيرة"],

  // editor.ts
  "{language} editor": ["Éditeur {language}", "محرر {language}"],
  "Text": ["Texte", "نص"],
  "Ln {line}, Col {column}": ["Li {line}, Col {column}", "سطر {line}، عمود {column}"],
  "Read-only": ["Lecture seule", "للقراءة فقط"],

  // preview.ts
  "image": ["image", "صورة"],
  "{url} (web images are not loaded)": ["{url} (les images web ne sont pas chargées)", "{url} (لا يتم تحميل صور الويب)"],

  // terminal.ts
  "Terminal input": ["Saisie du terminal", "إدخال الطرفية"],

  // conversation.ts: attachments, prompt markers and message actions
  "{count} B": ["{count} o", "{count} بايت"],
  "{count} KB": ["{count} Ko", "{count} كيلوبايت"],
  "{count} MB": ["{count} Mo", "{count} ميغابايت"],
  "Prompt Markers": ["Marqueurs de prompts", "علامات المحث"],
  "Prompt": ["Prompt", "محث"],
  "Jump to latest": ["Aller au plus récent", "الانتقال إلى الأحدث"],
  "Attached files": ["Fichiers joints", "الملفات المرفقة"],
  "Attach a file": ["Joindre un fichier", "إرفاق ملف"],
  "Remove {name}": ["Retirer {name}", "إزالة {name}"],
  "Copy message": ["Copier le message", "نسخ الرسالة"],
  "Copy code": ["Copier le code", "نسخ الشيفرة"],
  "Copy": ["Copier", "نسخ"],
  "Copy as plain text": ["Copier en texte brut", "نسخ كنص عادي"],
  "Copy as Plain Text": ["Copier en texte brut", "نسخ كنص عادي"],
  "Copy Selection": ["Copier la sélection", "نسخ التحديد"],
  "Copied.": ["Copié.", "تم النسخ."],
  "Edit this prompt": ["Modifier ce prompt", "تعديل هذا المحث"],
  "Edit": ["Modifier", "تعديل"],
  "Ask again for this reply": ["Redemander cette réponse", "طلب هذا الرد مجددًا"],
  "Ask Again": ["Redemander", "اطلب مجددًا"],
  "Fork the conversation here": ["Bifurquer la conversation ici", "تفريع المحادثة من هنا"],
  "Fork Conversation Here": ["Bifurquer la conversation ici", "تفريع المحادثة من هنا"],
  "Save as Markdown": ["Enregistrer en Markdown", "حفظ بتنسيق Markdown"],
  "Save as Markdown…": ["Enregistrer en Markdown…", "حفظ بتنسيق Markdown…"],
  "Message saved.": ["Message enregistré.", "تم حفظ الرسالة."],
  "Share": ["Partager", "مشاركة"],
  "Share…": ["Partager…", "مشاركة…"],
  "Delete this prompt and everything after it": ["Supprimer ce prompt et tout ce qui suit", "حذف هذا المحث وكل ما يليه"],
  "Delete From Here": ["Supprimer à partir d’ici", "الحذف من هنا"],
  "More actions": ["Plus d’actions", "إجراءات أخرى"],
  "Editing a prompt. Sending it replaces it and everything after it.": [
    "Modification d’un prompt. L’envoyer le remplace, ainsi que tout ce qui suit.",
    "تعديل محث. إرساله يستبدله ويستبدل كل ما يليه.",
  ],
};
