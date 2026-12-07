module Palaver.Content.Curriculum.Grammar
    (availabilityLesson, preferenceLesson, quantityLesson, quantityCases, everydayStep) where

import Data.List.NonEmpty (NonEmpty (..))
import Palaver.Language
import Palaver.Content.Communication
import Palaver.Content.Communication.Everyday.Case
import Palaver.Content.Communication.Material
import Palaver.Content.Curriculum.Shared (introduceStep)
import Palaver.Content.Vocabulary (lexical)
import Palaver.Content.Course

-- Ask about coffee before any coffee reply: a reply shows its question as
-- context, which would give away the coffee question.
availabilityLesson :: Language -> LessonSource
availabilityLesson target = (lessonSource CourseLesson "cafe-availability" cafeAvailabilityLessonTitle
    (everydayStep (AskAvailability Tea) Study :|
        [everydayStep (AskAvailability Tea) TypedRecall
        ,everydayStep (AskAvailability Coffee) TypedRecall
        ,everydayStep (ReplyAvailability Available Tea) Study
        ,everydayStep (ReplyAvailability Available Tea) TypedRecall
        ,everydayStep (ReplyAvailability Unavailable Tea) Study
        ,everydayStep (ReplyAvailability Unavailable Tea) TypedRecall
        ,everydayStep (ReplyAvailability Available Coffee) Study
        ,everydayStep (ReplyAvailability Available Coffee) TypedRecall]))
    { lessonHelp = [HelpEntry "explain.availability-question" (availabilityQuestionHelp target) ["ask-tea-study"],HelpEntry "explain.availability-reply" (availabilityReplyHelp target) ["unavailable-tea-study"]]
    , lessonSkills = ["availability-question-pattern"]
    }

-- The last step has no Study step before it on purpose: the learner builds
-- the negative tea sentence from forms already shown, including the Finnish
-- elative and Czech accusative of "tea".
preferenceLesson :: Language -> LessonSource
preferenceLesson target = (lessonSource CourseLesson "cafe-preferences" cafePreferencesLessonTitle
    (everydayStep (ExpressPreference Likes Coffee) Study :|
        [everydayStep (ExpressPreference Likes Coffee) TypedRecall
        ,everydayStep (ExpressPreference DoesNotLike Coffee) Study
        ,everydayStep (ExpressPreference DoesNotLike Coffee) TypedRecall
        ,everydayStep (ExpressPreference Likes Tea) Study
        ,everydayStep (ExpressPreference Likes Tea) TypedRecall
        ,everydayStep (ExpressPreference DoesNotLike Tea) TypedRecall]))
    { lessonHelp = [HelpEntry "explain.preference-negation" (preferenceNegationHelp target) ["likes-coffee-study"]], lessonSkills = ["preference-negation"]
    }

quantityCases :: NonEmpty EverydayCase
quantityCases = RequestQuantity One Apple :|
    [RequestQuantity Two Apple, RequestQuantity Two TravelTicket, RequestQuantity Three TravelTicket]

-- "Three apples" has no Study step: it recombines the numbers, noun forms
-- and classifiers of the four worked requests.
quantityLesson :: Language -> LessonSource
quantityLesson target = (lessonSource CourseLesson "quantities" quantitiesLessonTitle steps)
    { lessonHelp = [HelpEntry "explain.small-quantities" (smallQuantitiesHelp target) ["request-two-apple-study"]], lessonSkills = ["small-quantity-pattern"]
    }
  where
    steps = introduceStep (lexical "apple_N") :| (concatMap worked quantityCases <> [everydayStep (RequestQuantity Three Apple) TypedRecall])
    worked selected = [everydayStep selected Study, everydayStep selected TypedRecall]

everydayStep :: EverydayCase -> Assessment -> (StepId,LessonStep)
everydayStep selected assessment = (StepId (everydayCaseKey selected <> "-" <> assessmentText assessment),
    Task (Communication (EverydayTask selected assessment)))


cafeAvailabilityLessonTitle :: Localized
cafeAvailabilityLessonTitle = localized
        ((English, "What’s available?") :|
        [(German, "Was gibt es?"),
         (Swedish, "Vad finns?"),
         (Finnish, "Mitä on saatavilla?"),
         (Czech, "Co máte?"),
         (French, "Qu’y a-t-il ?"),
         (Mandarin, "有什么？")])

cafePreferencesLessonTitle :: Localized
cafePreferencesLessonTitle = localized
        ((English, "Likes and dislikes") :|
        [(German, "Was du magst"),
         (Swedish, "Vad du tycker om"),
         (Finnish, "Mistä pidät"),
         (Czech, "Co vám chutná"),
         (French, "Vos préférences"),
         (Mandarin, "喜好")])

quantitiesLessonTitle :: Localized
quantitiesLessonTitle = localized
        ((English, "How many?") :|
        [(German, "Wie viele?"),
         (Swedish, "Hur många?"),
         (Finnish, "Kuinka monta?"),
         (Czech, "Kolik kusů?"),
         (French, "Combien ?"),
         (Mandarin, "要几个？")])

availabilityQuestionHelp :: Language -> Localized
availabilityQuestionHelp English = localized
        ((German, "Beginne die Frage mit Do you have und nenne dann das Getränk: tea oder coffee.") :|
        [(Swedish, "Börja frågan med Do you have och lägg till drycken: tea eller coffee."),
         (Finnish, "Aloita kysymys sanoilla Do you have ja lisää juoma: tea tai coffee."),
         (Czech, "Otázku začněte slovy Do you have a přidejte nápoj: tea nebo coffee."),
         (French, "Commencez la question par Do you have, puis ajoutez la boisson : tea ou coffee."),
         (Mandarin, "用 Do you have 开头，再加饮料名称 tea 或 coffee，构成问句。")])
availabilityQuestionHelp German = localized
        ((English, "Begin this polite question with Haben Sie, then add the drink: Tee or Kaffee.") :|
        [(Swedish, "Börja den här artiga frågan med Haben Sie och lägg till drycken: Tee eller Kaffee."),
         (Finnish, "Aloita tämä kohtelias kysymys sanoilla Haben Sie ja lisää juoma: Tee tai Kaffee."),
         (Czech, "Tuto zdvořilou otázku začněte slovy Haben Sie a přidejte nápoj: Tee nebo Kaffee."),
         (French, "Commencez cette question polie par Haben Sie, puis ajoutez la boisson : Tee ou Kaffee."),
         (Mandarin, "这个礼貌问句用 Haben Sie 开头，再加饮料名称 Tee 或 Kaffee。")])
availabilityQuestionHelp Swedish = localized
        ((English, "Start with Har ni to ask the café what it has. Add the drink: te or kaffe.") :|
        [(German, "Beginne mit Har ni, um nach dem Angebot des Cafés zu fragen. Nenne dann das Getränk: te oder kaffe."),
         (Finnish, "Aloita sanoilla Har ni, kun kysyt kahvilan tarjonnasta. Lisää juoma: te tai kaffe."),
         (Czech, "Začněte slovy Har ni, když se ptáte na nabídku kavárny. Přidejte nápoj: te nebo kaffe."),
         (French, "Commencez par Har ni pour demander ce que propose le café. Ajoutez la boisson : te ou kaffe."),
         (Mandarin, "询问咖啡馆供应什么时，用 Har ni 开头，再加饮料名称 te 或 kaffe。")])
availabilityQuestionHelp Finnish = localized
        ((English, "Ask with Onko teillä …? Here, -ko marks a question. Use teetä for tea and kahvia for coffee.") :|
        [(German, "Frage mit Onko teillä …? Hier kennzeichnet -ko eine Frage. Verwende teetä für Tee und kahvia für Kaffee."),
         (Swedish, "Fråga med Onko teillä …? Här markerar -ko en fråga. Använd teetä för te och kahvia för kaffe."),
         (Czech, "Ptejte se pomocí Onko teillä …? Zde -ko označuje otázku. Pro čaj použijte teetä, pro kávu kahvia."),
         (French, "Posez la question avec Onko teillä …? Ici, -ko marque une question. Utilisez teetä pour le thé et kahvia pour le café."),
         (Mandarin, "用 Onko teillä …? 提问；这里 -ko 表示疑问。茶用 teetä，咖啡用 kahvia。")])
availabilityQuestionHelp Czech = localized
        ((English, "Ask politely with Máte …? Use čaj for tea and kávu for coffee in this question.") :|
        [(German, "Frage höflich mit Máte …? Verwende in dieser Frage čaj für Tee und kávu für Kaffee."),
         (Swedish, "Fråga artigt med Máte …? Använd čaj för te och kávu för kaffe i den här frågan."),
         (Finnish, "Kysy kohteliaasti sanoilla Máte …? Käytä tässä kysymyksessä teestä muotoa čaj ja kahvista muotoa kávu."),
         (French, "Posez une question polie avec Máte …? Dans cette question, utilisez čaj pour le thé et kávu pour le café."),
         (Mandarin, "用 Máte …? 礼貌提问。在这个问句中，茶用 čaj，咖啡用 kávu。")])
availabilityQuestionHelp French = localized
        ((English, "In this spoken question, keep the order vous avez and raise your voice at the end. Use du thé or du café.") :|
        [(German, "Behalte in dieser gesprochenen Frage die Reihenfolge vous avez bei und hebe am Ende die Stimme. Verwende du thé oder du café."),
         (Swedish, "Behåll ordföljden vous avez i den här talade frågan och höj rösten på slutet. Använd du thé eller du café."),
         (Finnish, "Säilytä tässä puhekielen kysymyksessä sanajärjestys vous avez ja nosta sävelkorkeutta lopussa. Käytä muotoa du thé tai du café."),
         (Czech, "V této mluvené otázce zachovejte pořadí vous avez a na konci zvedněte hlas. Použijte du thé nebo du café."),
         (Mandarin, "这个口语问句保留 vous avez 的词序，句末用升调。饮料用 du thé 或 du café。")])
availabilityQuestionHelp Mandarin = localized
        ((English, "Put 有 (yǒu) before the drink and 吗 (ma) at the end to ask whether it is available.") :|
        [(German, "Setze 有 (yǒu) vor das Getränk und 吗 (ma) ans Ende, um zu fragen, ob es das Getränk gibt."),
         (Swedish, "Sätt 有 (yǒu) före drycken och 吗 (ma) sist för att fråga om drycken finns."),
         (Finnish, "Lisää 有 (yǒu) juoman eteen ja 吗 (ma) loppuun, kun kysyt, onko juomaa saatavilla."),
         (Czech, "Vložte 有 (yǒu) před nápoj a 吗 (ma) na konec, když se ptáte, zda je nápoj k dispozici."),
         (French, "Placez 有 (yǒu) avant la boisson et 吗 (ma) à la fin pour demander si elle est disponible.")])

availabilityReplyHelp :: Language -> Localized
availabilityReplyHelp English = localized
        ((German, "Vergleiche we have mit we don't have. Have und der Name des Getränks bleiben unverändert.") :|
        [(Swedish, "Jämför we have med we don't have. Have och dryckens namn ändras inte."),
         (Finnish, "Vertaa ilmauksia we have ja we don't have. Have ja juoman nimi pysyvät samoina."),
         (Czech, "Porovnejte we have a we don't have. Have ani název nápoje se nemění."),
         (French, "Comparez we have et we don't have. Have et le nom de la boisson ne changent pas."),
         (Mandarin, "比较 we have 和 we don't have。have 和饮料名称的形式都不变。")])
availabilityReplyHelp German = localized
        ((English, "For a negative reply about these drinks, put keinen before Tee or Kaffee: wir haben keinen …") :|
        [(Swedish, "I ett nekande svar om de här dryckerna står keinen före Tee eller Kaffee: wir haben keinen …"),
         (Finnish, "Näitä juomia koskevassa kielteisessä vastauksessa keinen tulee sanojen Tee tai Kaffee eteen: wir haben keinen …"),
         (Czech, "V záporné odpovědi o těchto nápojích vložte keinen před Tee nebo Kaffee: wir haben keinen …"),
         (French, "Dans une réponse négative sur ces boissons, placez keinen avant Tee ou Kaffee : wir haben keinen …"),
         (Mandarin, "回答没有这些饮料时，在 Tee 或 Kaffee 前用 keinen：wir haben keinen …")])
availabilityReplyHelp Swedish = localized
        ((English, "Put inte after har in a negative reply: vi har inte … The drink’s form stays the same.") :|
        [(German, "Setze inte in der verneinten Antwort nach har: vi har inte … Die Form des Getränks bleibt gleich."),
         (Finnish, "Kielteisessä vastauksessa inte tulee sanan har jälkeen: vi har inte … Juoman muoto ei muutu."),
         (Czech, "V záporné odpovědi vložte inte za har: vi har inte … Tvar názvu nápoje se nemění."),
         (French, "Placez inte après har dans une réponse négative : vi har inte … La forme de la boisson ne change pas."),
         (Mandarin, "否定回答中，inte 放在 har 后面：vi har inte … 饮料名称形式不变。")])
availabilityReplyHelp Finnish = localized
        ((English, "Compare meillä on with meillä ei ole. These drinks keep the forms teetä and kahvia in both replies.") :|
        [(German, "Vergleiche meillä on mit meillä ei ole. Diese Getränke behalten in beiden Antworten die Formen teetä und kahvia."),
         (Swedish, "Jämför meillä on med meillä ei ole. De här dryckerna har formerna teetä och kahvia i båda svaren."),
         (Czech, "Porovnejte meillä on a meillä ei ole. Tyto nápoje mají v obou odpovědích tvary teetä a kahvia."),
         (French, "Comparez meillä on et meillä ei ole. Ces boissons gardent les formes teetä et kahvia dans les deux réponses."),
         (Mandarin, "比较 meillä on 和 meillä ei ole。两种回答中，饮料名称都用 teetä、kahvia。")])
availabilityReplyHelp Czech = localized
        ((English, "Change máme to nemáme for a negative reply. The drink keeps the same form: čaj or kávu.") :|
        [(German, "Verneine máme mit nemáme. Das Getränk behält dieselbe Form: čaj oder kávu."),
         (Swedish, "Byt máme mot nemáme för ett nekande svar. Drycken har samma form: čaj eller kávu."),
         (Finnish, "Vaihda máme kielteiseen muotoon nemáme. Juoman muoto pysyy samana: čaj tai kávu."),
         (French, "Pour une réponse négative, remplacez máme par nemáme. La boisson garde la même forme : čaj ou kávu."),
         (Mandarin, "把 máme 改为 nemáme 就构成否定回答。饮料名称形式不变：čaj 或 kávu。")])
availabilityReplyHelp French = localized
        ((English, "For a negative reply, use n' … pas around avons and change du to de: nous n'avons pas de …") :|
        [(German, "Setze in der verneinten Antwort n' … pas um avons und ersetze du durch de: nous n'avons pas de …"),
         (Swedish, "Sätt n' … pas runt avons i ett nekande svar och byt du mot de: nous n'avons pas de …"),
         (Finnish, "Kielteisessä vastauksessa n' … pas ympäröi verbin avons, ja du vaihtuu muotoon de: nous n'avons pas de …"),
         (Czech, "V záporné odpovědi vložte n' … pas kolem avons a změňte du na de: nous n'avons pas de …"),
         (Mandarin, "否定回答用 n' … pas 包围 avons，并把 du 改为 de：nous n'avons pas de …")])
availabilityReplyHelp Mandarin = localized
        ((English, "Compare 有 (yǒu) with 没有 (méiyǒu) for a negative reply. Leave out the question particle 吗 (ma) when replying.") :|
        [(German, "Vergleiche 有 (yǒu) mit der verneinten Antwort 没有 (méiyǒu). Lass in der Antwort die Fragepartikel 吗 (ma) weg."),
         (Swedish, "Jämför 有 (yǒu) med det nekande 没有 (méiyǒu). Ta bort frågepartikeln 吗 (ma) när du svarar."),
         (Finnish, "Vertaa myönteistä 有 (yǒu) ja kielteistä 没有 (méiyǒu). Jätä kysymyspartikkeli 吗 (ma) pois vastauksesta."),
         (Czech, "Porovnejte 有 (yǒu) a záporné 没有 (méiyǒu). V odpovědi vynechte tázací částici 吗 (ma)."),
         (French, "Comparez 有 (yǒu) et la réponse négative 没有 (méiyǒu). Retirez la particule interrogative 吗 (ma) dans la réponse.")])

preferenceNegationHelp :: Language -> Localized
preferenceNegationHelp English = localized
        ((German, "Setze don't vor like, um zu sagen, dass du etwas nicht magst. Like bleibt unverändert.") :|
        [(Swedish, "Sätt don't före like för att säga att du inte tycker om något. Like ändras inte."),
         (Finnish, "Lisää don't sanan like eteen, kun kerrot, ettet pidä jostakin. Like pysyy samana."),
         (Czech, "Když říkáte, že vám něco nechutná, vložte don't před like. Tvar like se nemění."),
         (French, "Pour dire que vous n’aimez pas quelque chose, placez don't avant like. Like ne change pas."),
         (Mandarin, "表示自己不喜欢某样东西时，在 like 前加 don't。like 的形式不变。")])
preferenceNegationHelp German = localized
        ((English, "In this pattern, put nicht after the drink: ich mag … nicht.") :|
        [(Swedish, "I det här mönstret står nicht efter drycken: ich mag … nicht."),
         (Finnish, "Tässä rakenteessa nicht tulee juoman nimen jälkeen: ich mag … nicht."),
         (Czech, "V této vazbě stojí nicht za názvem nápoje: ich mag … nicht."),
         (French, "Dans cette construction, placez nicht après la boisson : ich mag … nicht."),
         (Mandarin, "在这个句型中，nicht 放在饮料名称后面：ich mag … nicht。")])
preferenceNegationHelp Swedish = localized
        ((English, "Tycker om means “like” here. To say you don’t like something, put inte between tycker and om.") :|
        [(German, "Tycker om bedeutet hier „mögen“. Um zu sagen, dass du etwas nicht magst, setze inte zwischen tycker und om."),
         (Finnish, "Tycker om tarkoittaa tässä pitämistä jostakin. Kielteisessä ilmauksessa inte tulee sanojen tycker ja om väliin."),
         (Czech, "Tycker om zde znamená „mít rád“. Zápor inte vložte mezi tycker a om."),
         (French, "Tycker om signifie ici « aimer ». Pour dire que vous n’aimez pas quelque chose, placez inte entre tycker et om."),
         (Mandarin, "这里 tycker om 表示“喜欢”。表示“不喜欢”时，把 inte 放在 tycker 和 om 之间。")])
preferenceNegationHelp Finnish = localized
        ((English, "Compare pidän with en pidä. The drink keeps the same form in both: kahvista or teestä.") :|
        [(German, "Vergleiche pidän mit en pidä. Das Getränk behält in beiden Formen dieselbe Endung: kahvista oder teestä."),
         (Swedish, "Jämför pidän med en pidä. Drycken har samma form i båda: kahvista eller teestä."),
         (Czech, "Porovnejte pidän a en pidä. Název nápoje má v obou větách stejný tvar: kahvista nebo teestä."),
         (French, "Comparez pidän et en pidä. La boisson garde la même forme dans les deux cas : kahvista ou teestä."),
         (Mandarin, "比较肯定形式 pidän 和否定形式 en pidä。两种句子中的饮料名称形式相同：kahvista 或 teestä。")])
preferenceNegationHelp Czech = localized
        ((English, "Change mám to nemám for the negative. Use rád or ráda for yourself; the drink keeps its form.") :|
        [(German, "Verneine mám mit nemám. Verwende rád oder ráda für dich selbst; die Form des Getränks bleibt gleich."),
         (Swedish, "Byt mám mot nemám för att neka. Använd rád eller ráda om dig själv; dryckens form ändras inte."),
         (Finnish, "Vaihda mám kielteiseen muotoon nemám. Käytä itsestäsi muotoa rád tai ráda; juoman muoto ei muutu."),
         (French, "Pour la négation, remplacez mám par nemám. Utilisez rád ou ráda pour parler de vous ; la forme de la boisson reste la même."),
         (Mandarin, "把 mám 改为 nemám 就构成否定。根据说话者使用 rád 或 ráda；饮料名称的形式不变。")])
preferenceNegationHelp French = localized
        ((English, "Use ne … pas around the verb. Before aime, ne becomes n'. Keep the drink’s article: le café, le thé.") :|
        [(German, "Setze ne … pas um das Verb. Vor aime wird ne zu n'. Behalte den Artikel des Getränks: le café, le thé."),
         (Swedish, "Sätt ne … pas runt verbet. Före aime blir ne till n'. Behåll dryckens artikel: le café, le thé."),
         (Finnish, "Aseta ne … pas verbin ympärille. Aime-sanan edellä ne lyhenee muotoon n'. Säilytä juoman artikkeli: le café, le thé."),
         (Czech, "Zápor tvoří ne … pas kolem slovesa. Před aime se ne mění na n'. Zachovejte člen u nápoje: le café, le thé."),
         (Mandarin, "用 ne … pas 包围动词。aime 前的 ne 缩写为 n'。饮料名称前保留冠词：le café、le thé。")])
preferenceNegationHelp Mandarin = localized
        ((English, "Put 不 (bù) before 喜欢 (xǐhuan) to say you don’t like something. The rest of this sentence stays the same.") :|
        [(German, "Setze 不 (bù) vor 喜欢 (xǐhuan), um zu sagen, dass du etwas nicht magst. Der Rest dieses Satzes bleibt gleich."),
         (Swedish, "Sätt 不 (bù) före 喜欢 (xǐhuan) för att säga att du inte tycker om något. Resten av den här meningen ändras inte."),
         (Finnish, "Lisää 不 (bù) sanan 喜欢 (xǐhuan) eteen, kun kerrot, ettet pidä jostakin. Muu osa tästä lauseesta pysyy samana."),
         (Czech, "Když říkáte, že vám něco nechutná, vložte 不 (bù) před 喜欢 (xǐhuan). Zbytek této věty se nemění."),
         (French, "Placez 不 (bù) avant 喜欢 (xǐhuan) pour dire que vous n’aimez pas quelque chose. Le reste de cette phrase ne change pas.")])

smallQuantitiesHelp :: Language -> Localized
smallQuantitiesHelp English = localized
        ((German, "Nach one steht die Einzahl. Nach two oder three steht die Mehrzahl: apples oder travel tickets.") :|
        [(Swedish, "Efter one står substantivet i singular. Efter two eller three används plural: apples eller travel tickets."),
         (Finnish, "Sanan one jälkeen tulee yksikkö. Sanojen two ja three jälkeen käytetään monikkoa: apples tai travel tickets."),
         (Czech, "Po one je jednotné číslo. Po two nebo three použijte množné číslo: apples nebo travel tickets."),
         (French, "Après one, utilisez le singulier. Après two ou three, utilisez le pluriel : apples ou travel tickets."),
         (Mandarin, "one 后用名词单数；two 或 three 后用复数 apples 或 travel tickets。")])
smallQuantitiesHelp German = localized
        ((English, "Request one apple with einen Apfel. With zwei or drei, use the plural: Äpfel or Fahrkarten.") :|
        [(Swedish, "Be om ett äpple med einen Apfel. Med zwei eller drei används plural: Äpfel eller Fahrkarten."),
         (Finnish, "Pyydä yhtä omenaa muodossa einen Apfel. Lukujen zwei ja drei kanssa käytä monikkoa: Äpfel tai Fahrkarten."),
         (Czech, "O jedno jablko požádejte pomocí einen Apfel. Se zwei nebo drei použijte množné číslo: Äpfel nebo Fahrkarten."),
         (French, "Demandez une pomme avec einen Apfel. Avec zwei ou drei, utilisez le pluriel : Äpfel ou Fahrkarten."),
         (Mandarin, "要一个苹果时用 einen Apfel。zwei 或 drei 后用复数 Äpfel 或 Fahrkarten。")])
smallQuantitiesHelp Swedish = localized
        ((English, "Compare ett äpple with två äpplen. With två or tre, use the plural: äpplen or biljetter.") :|
        [(German, "Vergleiche ett äpple mit två äpplen. Verwende mit två oder tre die Mehrzahl: äpplen oder biljetter."),
         (Finnish, "Vertaa muotoja ett äpple ja två äpplen. Lukujen två ja tre kanssa käytä monikkoa: äpplen tai biljetter."),
         (Czech, "Porovnejte ett äpple a två äpplen. Se två nebo tre použijte množné číslo: äpplen nebo biljetter."),
         (French, "Comparez ett äpple et två äpplen. Avec två ou tre, utilisez le pluriel : äpplen ou biljetter."),
         (Mandarin, "比较 ett äpple 和 två äpplen。två 或 tre 后用复数 äpplen 或 biljetter。")])
smallQuantitiesHelp Finnish = localized
        ((English, "Compare yksi omena with kaksi omenaa. After kaksi or kolme in these requests, use omenaa or matkalippua, the singular partitive forms.") :|
        [(German, "Vergleiche yksi omena mit kaksi omenaa. Verwende in diesen Bitten nach kaksi oder kolme omenaa oder matkalippua, die Formen des Partitivs Singular."),
         (Swedish, "Jämför yksi omena med kaksi omenaa. Efter kaksi eller kolme i de här beställningarna används omenaa eller matkalippua, formerna för partitiv singular."),
         (Czech, "Porovnejte yksi omena a kaksi omenaa. Po kaksi nebo kolme v těchto žádostech použijte omenaa nebo matkalippua, tvary partitivu jednotného čísla."),
         (French, "Comparez yksi omena et kaksi omenaa. Après kaksi ou kolme dans ces demandes, utilisez omenaa ou matkalippua, les formes du partitif singulier."),
         (Mandarin, "比较 yksi omena 和 kaksi omenaa。在这些请求中，kaksi 或 kolme 后用单数部分格形式 omenaa 或 matkalippua。")])
smallQuantitiesHelp Czech = localized
        ((English, "Compare jedno jablko with dvě jablka. In these requests, use dvě or tři with jablka or jízdenky.") :|
        [(German, "Vergleiche jedno jablko mit dvě jablka. Verwende in diesen Bitten dvě oder tři mit jablka oder jízdenky."),
         (Swedish, "Jämför jedno jablko med dvě jablka. I de här beställningarna används dvě eller tři med jablka eller jízdenky."),
         (Finnish, "Vertaa muotoja jedno jablko ja dvě jablka. Käytä näissä pyynnöissä sanoja dvě tai tři muotojen jablka ja jízdenky kanssa."),
         (French, "Comparez jedno jablko et dvě jablka. Dans ces demandes, utilisez dvě ou tři avec jablka ou jízdenky."),
         (Mandarin, "比较 jedno jablko 和 dvě jablka。在这些请求中，dvě 或 tři 与 jablka 或 jízdenky 搭配。")])
smallQuantitiesHelp French = localized
        ((English, "Compare une pomme with deux pommes. With deux or trois, use the plural: pommes or billets. The final s is silent.") :|
        [(German, "Vergleiche une pomme mit deux pommes. Verwende mit deux oder trois die Mehrzahl: pommes oder billets. Das abschließende s ist stumm."),
         (Swedish, "Jämför une pomme med deux pommes. Med deux eller trois används plural: pommes eller billets. Det sista s:et uttalas inte."),
         (Finnish, "Vertaa muotoja une pomme ja deux pommes. Lukujen deux ja trois kanssa käytä monikkoa: pommes tai billets. Lopun s ei äänny."),
         (Czech, "Porovnejte une pomme a deux pommes. S deux nebo trois použijte množné číslo: pommes nebo billets. Koncové s se nevyslovuje."),
         (Mandarin, "比较 une pomme 和 deux pommes。deux 或 trois 后用复数 pommes 或 billets；词尾的 s 不发音。")])
smallQuantitiesHelp Mandarin = localized
        ((English, "Put a classifier after the number: 个 (ge) for apples, 张 (zhāng) for tickets. These requests use 两 (liǎng) for two.") :|
        [(German, "Setze ein Zählwort nach der Zahl: 个 (ge) für Äpfel, 张 (zhāng) für Fahrkarten. Diese Bitten verwenden 两 (liǎng) für zwei."),
         (Swedish, "Sätt ett klassifikationsord efter talet: 个 (ge) för äpplen, 张 (zhāng) för biljetter. De här beställningarna använder 两 (liǎng) för två."),
         (Finnish, "Lisää lukusanan jälkeen luokitin: 个 (ge) omenoille, 张 (zhāng) lipuille. Näissä pyynnöissä kahta tarkoittaa 两 (liǎng)."),
         (Czech, "Za číslovku vložte klasifikátor: 个 (ge) pro jablka, 张 (zhāng) pro jízdenky. Tyto žádosti používají 两 (liǎng) pro dvě."),
         (French, "Placez un classificateur après le nombre : 个 (ge) pour les pommes, 张 (zhāng) pour les billets. Ces demandes utilisent 两 (liǎng) pour deux.")])
