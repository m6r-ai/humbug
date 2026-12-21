/**
 * The French and Arabic for the English text of the window's panels, keyed by the English.
 */
export const PART: Record<string, [french: string, arabic: string]> = {
  // files-panel.ts
  "Open in Preview": ["Ouvrir dans l'aperçu", "فتح في المعاينة"],
  "Open in Conversation": ["Ouvrir dans la conversation", "فتح في المحادثة"],
  "Open in Diff": ["Ouvrir dans le diff", "فتح في الفروق"],
  "Open in Editor": ["Ouvrir dans l'éditeur", "فتح في المحرر"],
  "Duplicate": ["Dupliquer", "تكرار"],
  "Rename…": ["Renommer…", "إعادة تسمية…"],
  "Rename {name} to:": ["Renommer {name} en :", "إعادة تسمية {name} إلى:"],
  "Rename": ["Renommer", "إعادة التسمية"],
  "Delete…": ["Supprimer…", "حذف…"],
  "Name the new file:": ["Nom du nouveau fichier :", "اسم الملف الجديد:"],
  "New File.txt": ["Nouveau fichier.txt", "ملف جديد.txt"],
  "Make File": ["Créer le fichier", "إنشاء الملف"],
  "Name the new folder:": ["Nom du nouveau dossier :", "اسم المجلد الجديد:"],
  "New Folder": ["Nouveau dossier", "مجلد جديد"],
  "Make Folder": ["Créer le dossier", "إنشاء المجلد"],
  "New Folder…": ["Nouveau dossier…", "مجلد جديد…"],
  "New File…": ["Nouveau fichier…", "ملف جديد…"],

  // conversations-panel.ts
  "Pinned": ["Épinglés", "مثبت"],
  "Conversations": ["Conversations", "المحادثات"],
  "No conversations yet.": ["Aucune conversation pour l'instant.", "لا توجد محادثات بعد."],
  "The conversations folder": ["Le dossier des conversations", "مجلد المحادثات"],
  "Unpin": ["Détacher", "إلغاء التثبيت"],
  "Pin": ["Épingler", "تثبيت"],
  "New Conversation": ["Nouvelle conversation", "محادثة جديدة"],

  // vcs-panel.ts
  "modified": ["modifié", "معدَّل"],
  "added": ["ajouté", "مُضاف"],
  "deleted": ["supprimé", "محذوف"],
  "renamed": ["renommé", "أُعيدت تسميته"],
  "copied": ["copié", "منسوخ"],
  "untracked": ["non suivi", "غير متتبَّع"],
  "unknown": ["inconnu", "غير معروف"],
  "This mindspace is not in a git repository.": ["Cet espace mental n'est pas dans un dépôt git.", "هذه المساحة الذهنية ليست في مستودع git."],
  "No uncommitted changes.": ["Aucune modification non validée.", "لا توجد تغييرات غير مُودَعة."],
  "Mindspace root": ["Racine de l'espace mental", "جذر المساحة الذهنية"],

  // journal-panel.ts
  "Forget All Changes…": ["Oublier toutes les modifications…", "نسيان كل التغييرات…"],
  "{count} older change is not shown.|{count} older changes are not shown.": [
    "{count} modification plus ancienne n'est pas affichée.|{count} modifications plus anciennes ne sont pas affichées.",
    "تغيير أقدم واحد غير معروض.|تغييران أقدم غير معروضين.|{count} تغييرات أقدم غير معروضة.|{count} تغييرًا أقدم غير معروض.",
  ],
  "No changes have been recorded.": ["Aucune modification n'a été enregistrée.", "لم يُسجَّل أي تغيير."],
  "conversation {conversation}": ["conversation {conversation}", "المحادثة {conversation}"],
  "this change cannot be reverted": ["cette modification ne peut pas être annulée", "لا يمكن التراجع عن هذا التغيير"],
  "View the Version This Change Produced": ["Voir la version produite par cette modification", "عرض النسخة التي أنتجها هذا التغيير"],
  "View the Version This Change Replaced": ["Voir la version remplacée par cette modification", "عرض النسخة التي استبدلها هذا التغيير"],
  "Compare with Current": ["Comparer avec la version actuelle", "مقارنة بالنسخة الحالية"],
  "Revert This Change…": ["Annuler cette modification…", "التراجع عن هذا التغيير…"],
  "Restore to This Point…": ["Revenir à ce point…", "الاستعادة إلى هذه النقطة…"],
  "Forget This Change and Everything Before It…": ["Oublier cette modification et toutes les précédentes…", "نسيان هذا التغيير وكل ما قبله…"],

  // trash-panel.ts
  "Empty Trash": ["Vider la corbeille", "إفراغ سلة المهملات"],
  "Trash is empty.": ["La corbeille est vide.", "سلة المهملات فارغة."],
  "Unknown location": ["Emplacement inconnu", "موقع غير معروف"],
  "Open": ["Ouvrir", "فتح"],
  "Restore": ["Restaurer", "استعادة"],
  "Delete Forever…": ["Supprimer définitivement…", "حذف نهائي…"],

  // search-panel.ts
  "Search the mindspace": ["Rechercher dans l'espace mental", "البحث في المساحة الذهنية"],
  "Match case": ["Respecter la casse", "مطابقة الحالة"],
  "Whole word": ["Mot entier", "مطابقة الكلمة كاملة"],
  "Regular expression": ["Expression régulière", "تعبير نمطي"],
  "Hidden files": ["Fichiers cachés", "الملفات المخفية"],
  "{count} result|{count} results": ["{count} résultat|{count} résultats", "نتيجة واحدة|نتيجتان|{count} نتائج|{count} نتيجة"],
  "{count} file|{count} files": ["{count} fichier|{count} fichiers", "ملف واحد|ملفان|{count} ملفات|{count} ملفًا"],
  "Nothing found.": ["Aucun résultat.", "لا توجد نتائج."],
  "{results} in {files} (only the first are shown)": ["{results} dans {files} (seuls les premiers sont affichés)", "{results} في {files} (تُعرض الأولى فقط)"],
  "{results} in {files}": ["{results} dans {files}", "{results} في {files}"],
  "Searching…": ["Recherche…", "جارٍ البحث…"],
  "File name matches": ["Le nom du fichier correspond", "اسم الملف مطابق"],
};
