; Languages and texts of the Tero Subtitler installer for Windows.
; Included by installscript_win.iss (#include), so it is not compiled on its own.
;
; To add a language:
;   1. Add its line to [Languages] with the Inno Setup .isl file (compiler:Languages\...).
;   2. Translate every message of [CustomMessages] with the same name as prefix
;      (for example "french.TypeFull=..."). A message without translation shows the English text.
;
; Messages without prefix are the English (default) text. %1, %2... are replaced by the script.
; Keep this file in UTF-8 with BOM, so Inno Setup reads the accented characters correctly.

[Languages]
Name: "english";             MessagesFile: "compiler:Default.isl"
Name: "spanish";             MessagesFile: "compiler:Languages\Spanish.isl"
Name: "brazilianportuguese"; MessagesFile: "compiler:Languages\BrazilianPortuguese.isl"
Name: "bulgarian";           MessagesFile: "compiler:Languages\Bulgarian.isl"
Name: "german";              MessagesFile: "compiler:Languages\German.isl"
Name: "italian";             MessagesFile: "compiler:Languages\Italian.isl"
Name: "russian";             MessagesFile: "compiler:Languages\Russian.isl"
Name: "slovenian";           MessagesFile: "compiler:Languages\Slovenian.isl"
Name: "turkish";             MessagesFile: "compiler:Languages\Turkish.isl"
Name: "chinesesimplified";   MessagesFile: "compiler:Languages\ChineseSimplified.isl"

[CustomMessages]
Dictionaries=Spell checking dictionaries
OtherTasks=Other tasks:
AssocSubtitles=Associate subtitle files with %1
TypeCompact=Compact installation
TypeFull=Full installation
TypeCustom=Custom installation
DownloadingFile=Downloading file %1 of %2
DownloadRetry=Downloading file %1 of %2 (try %3)
TeroRunning=%1 is open. Setup will close it to continue (if there are unsaved changes, %1 will ask you to save them).%n%nClick OK to close it, or Cancel to leave it open.
TeroStillRunning=%1 is still open. It may be waiting for you to save the changes.%n%nClose it, or click OK to try again.
TeroNotClosed=%1 is open. Close it and try again.

spanish.Dictionaries=Diccionarios ortográficos
spanish.OtherTasks=Otras tareas:
spanish.AssocSubtitles=Asociar los archivos de subtítulos con %1
spanish.TypeCompact=Instalación compacta
spanish.TypeFull=Instalación completa
spanish.TypeCustom=Instalación personalizada
spanish.DownloadingFile=Descargando el archivo %1 de %2
spanish.DownloadRetry=Descargando el archivo %1 de %2 (intento %3)
spanish.TeroRunning=%1 está abierto. El instalador lo va a cerrar para continuar (si hay cambios sin guardar, %1 va a preguntar si guardarlos).%n%nHaga clic en Aceptar para cerrarlo, o en Cancelar para dejarlo abierto.
spanish.TeroStillRunning=%1 sigue abierto. Puede estar esperando que guarde los cambios.%n%nCiérrelo, o haga clic en Aceptar para intentarlo de nuevo.
spanish.TeroNotClosed=%1 está abierto. Ciérrelo e inténtelo de nuevo.

brazilianportuguese.Dictionaries=Dicionários de verificação ortográfica
brazilianportuguese.OtherTasks=Outras tarefas:
brazilianportuguese.AssocSubtitles=Associar os arquivos de legenda ao %1
brazilianportuguese.TypeCompact=Instalação compacta
brazilianportuguese.TypeFull=Instalação completa
brazilianportuguese.TypeCustom=Instalação personalizada
brazilianportuguese.DownloadingFile=Baixando o arquivo %1 de %2
brazilianportuguese.DownloadRetry=Baixando o arquivo %1 de %2 (tentativa %3)
brazilianportuguese.TeroRunning=O %1 está aberto. O instalador vai fechá-lo para continuar (se houver alterações não salvas, o %1 vai perguntar se deseja salvá-las).%n%nClique em OK para fechá-lo, ou em Cancelar para deixá-lo aberto.
brazilianportuguese.TeroStillRunning=O %1 ainda está aberto. Ele pode estar esperando que você salve as alterações.%n%nFeche-o, ou clique em OK para tentar novamente.
brazilianportuguese.TeroNotClosed=O %1 está aberto. Feche-o e tente novamente.

bulgarian.Dictionaries=Речници за проверка на правописа
bulgarian.OtherTasks=Други задачи:
bulgarian.AssocSubtitles=Асоцииране на файловете със субтитри с %1
bulgarian.TypeCompact=Компактна инсталация
bulgarian.TypeFull=Пълна инсталация
bulgarian.TypeCustom=Инсталация по избор
bulgarian.DownloadingFile=Изтегляне на файл %1 от %2
bulgarian.DownloadRetry=Изтегляне на файл %1 от %2 (опит %3)
bulgarian.TeroRunning=%1 е отворен. Инсталаторът ще го затвори, за да продължи (ако има незапазени промени, %1 ще попита дали да ги запази).%n%nНатиснете OK, за да го затворите, или Отказ, за да остане отворен.
bulgarian.TeroStillRunning=%1 все още е отворен. Може би чака да запазите промените.%n%nЗатворете го или натиснете OK, за да опитате отново.
bulgarian.TeroNotClosed=%1 е отворен. Затворете го и опитайте отново.

german.Dictionaries=Wörterbücher für die Rechtschreibprüfung
german.OtherTasks=Weitere Aufgaben:
german.AssocSubtitles=Untertiteldateien mit %1 verknüpfen
german.TypeCompact=Minimale Installation
german.TypeFull=Vollständige Installation
german.TypeCustom=Benutzerdefinierte Installation
german.DownloadingFile=Datei %1 von %2 wird heruntergeladen
german.DownloadRetry=Datei %1 von %2 wird heruntergeladen (Versuch %3)
german.TeroRunning=%1 ist geöffnet. Das Setup schließt es, um fortzufahren (bei ungespeicherten Änderungen fragt %1, ob sie gespeichert werden sollen).%n%nKlicken Sie auf OK, um es zu schließen, oder auf Abbrechen, um es geöffnet zu lassen.
german.TeroStillRunning=%1 ist noch geöffnet. Möglicherweise wartet es darauf, dass Sie die Änderungen speichern.%n%nSchließen Sie es oder klicken Sie auf OK, um es erneut zu versuchen.
german.TeroNotClosed=%1 ist geöffnet. Schließen Sie es und versuchen Sie es erneut.

italian.Dictionaries=Dizionari controllo ortografico
italian.OtherTasks=Altre attività:
italian.AssocSubtitles=Associa file sottotitoli a %1
italian.TypeCompact=Installazione compatta
italian.TypeFull=Installazione completa
italian.TypeCustom=Installazione personalizzata
italian.DownloadingFile=Download file %1 / %2
italian.DownloadRetry=Download del file %1 / %2 (tentativo %3)
italian.TeroRunning=%1 è aperto.%n%nPer poter continuare l'installazione lo chiuderà (se ci sono modifiche non salvate, %1 chiederà di salvarle).%n%nPer chiuderlo seleziona 'OK', o 'Annulla' per lasciarlo aperto.
italian.TeroStillRunning=%1 è ancora aperto.%n%nPotrebbe essere in attesa che salvi le modifiche.%n%nChiudilo, o seleziona 'OK' per riprovare.
italian.TeroNotClosed=%1 è aperto.%n%nChiudilo e riprova.
italian.NameAndVersion={#MyAppName} {#AppVersion}
italian.LaunchProgram=Esegui {#MyAppName}
italian.AdditionalIcons=Collegamenti:
italian.CreateDesktopIcon=Crea collegamento programma sul &desktop
italian.CreateQuickLaunchIcon=Crea collegamento programma nella &barra 'Avvio veloce'
italian.AssocFileExtension=&Associa file con estensione '%2' a '%1'
italian.AssocingFileExtension=Associazione file con estensione '%2' a '%1'...

russian.Dictionaries=Словари для проверки орфографии
russian.OtherTasks=Другие задачи:
russian.AssocSubtitles=Связать файлы субтитров с %1
russian.TypeCompact=Компактная установка
russian.TypeFull=Полная установка
russian.TypeCustom=Выборочная установка
russian.DownloadingFile=Загрузка файла %1 из %2
russian.DownloadRetry=Загрузка файла %1 из %2 (попытка %3)
russian.TeroRunning=%1 открыт. Программа установки закроет его, чтобы продолжить (если есть несохранённые изменения, %1 предложит их сохранить).%n%nНажмите OK, чтобы закрыть его, или Отмена, чтобы оставить открытым.
russian.TeroStillRunning=%1 всё ещё открыт. Возможно, он ждёт, пока вы сохраните изменения.%n%nЗакройте его или нажмите OK, чтобы повторить попытку.
russian.TeroNotClosed=%1 открыт. Закройте его и повторите попытку.

slovenian.Dictionaries=Slovarji za preverjanje črkovanja
slovenian.OtherTasks=Druga opravila:
slovenian.AssocSubtitles=Poveži datoteke podnapisov s programom %1
slovenian.TypeCompact=Osnovna namestitev
slovenian.TypeFull=Polna namestitev
slovenian.TypeCustom=Namestitev po meri
slovenian.DownloadingFile=Prenašanje datoteke %1 od %2
slovenian.DownloadRetry=Prenašanje datoteke %1 od %2 (poskus %3)
slovenian.TeroRunning=%1 je odprt. Namestitveni program ga bo zaprl, da bo lahko nadaljeval (če so neshranjene spremembe, bo %1 vprašal, ali jih želite shraniti).%n%nKliknite V redu, da ga zaprete, ali Prekliči, da ostane odprt.
slovenian.TeroStillRunning=%1 je še vedno odprt. Morda čaka, da shranite spremembe.%n%nZaprite ga ali kliknite V redu za ponoven poskus.
slovenian.TeroNotClosed=%1 je odprt. Zaprite ga in poskusite znova.

turkish.Dictionaries=Yazım denetimi sözlükleri
turkish.OtherTasks=Diğer görevler:
turkish.AssocSubtitles=Altyazı dosyalarını %1 ile ilişkilendir
turkish.TypeCompact=Küçük kurulum
turkish.TypeFull=Tam kurulum
turkish.TypeCustom=Özel kurulum
turkish.DownloadingFile=Dosya indiriliyor: %1 / %2
turkish.DownloadRetry=Dosya indiriliyor: %1 / %2 (deneme %3)
turkish.TeroRunning=%1 açık. Kurulum devam etmek için onu kapatacak (kaydedilmemiş değişiklikler varsa %1 bunları kaydetmek isteyip istemediğinizi soracak).%n%nKapatmak için Tamam'a, açık bırakmak için İptal'e tıklayın.
turkish.TeroStillRunning=%1 hâlâ açık. Değişiklikleri kaydetmenizi bekliyor olabilir.%n%nKapatın veya yeniden denemek için Tamam'a tıklayın.
turkish.TeroNotClosed=%1 açık. Kapatıp yeniden deneyin.

chinesesimplified.Dictionaries=拼写检查词典
chinesesimplified.OtherTasks=其它任务：
chinesesimplified.AssocSubtitles=将字幕文件与 %1 关联
chinesesimplified.TypeCompact=精简安装
chinesesimplified.TypeFull=完整安装
chinesesimplified.TypeCustom=自定义安装
chinesesimplified.DownloadingFile=正在下载文件 %1 / %2
chinesesimplified.DownloadRetry=正在下载文件 %1 / %2 (尝试 %3)
chinesesimplified.TeroRunning=%1 正在运行。继续安装将关闭它（如果存在未保存的更改， %1 会提示您保存）。%n%n点击“确定”以关闭它，或点击“取消”以保持打开。
chinesesimplified.TeroStillRunning=%1 仍然在运行中。它可能在等待您保存更改。%n%n关闭它，或点击“确定”以再次尝试。
chinesesimplified.TeroNotClosed=%1 仍然在运行中。请关闭它并重试。
