# Карта модулей

Где какой тип лежит и почему именно там. Правило одно: модуль импортирует
только тех, кто ниже него в этой таблице. Листовые модули наверху не знают
ни о ком, кроме `ToParam`; чем ниже, тем больше модуль знает.

## Листовые: маленькие типы, ни от кого не зависят

| модуль | что в нём | типы |
| -- | -- | -- |
| `Heos.Time` | время | `Seconds` |
| `Heos.ToParam` | «как значение пишется в URL» | класс `ToParam`, `.=`, `.=?` |
| `Heos.Json` | общие правила разбора JSON: имена полей и два написания булева | `heosJson`, `YesNo`, `TrueFalse` |
| `Heos.Types.System` | раздел 4.1 спецификации: учётная запись и переключатель | `Credentials`, `OnOff` |
| `Heos.Types.Browse` | раздел 4.4: источники, поиск, что из найденного можно играть | `SourceId`, `ContainerId`, `MediaId`, `SearchCriteriaId`, `SearchKind`, `QueueMode`, `Playable`, `MusicSource`, `SearchCriterion`, `SearchResult`, `Found` |
| `Heos.Types.Player` | разделы 4.2 и 4.3: плеер, как он играет, что он играет | `PlayerId`, `GroupId`, `Network`, `Player`, `PlayState`, `RepeatMode`, `QueueId`, `Track` |
| `Heos.Types` | фасад над тремя файлами выше и булевами из `Json` | своих нет |

Деление по предмету, по группам команд спецификации: тип лежит там, где
команды, которые его шлют и получают. Кто ищет `SearchCriterion`, открывает
`Browse`, а не гадает, запись это или перечисление. Порядок внутри:
`System` и `Browse` ни от кого, `Player` от `Browse` (в `Track` есть `sid`
и `mid`).

Здесь только словарь протокола. Тип, у которого есть хозяин, лежит у
хозяина: параметры соединений в `Connection.Types` и `Connection.Avr`, кэш
в `Device`, `ProtocolError` в `Envelope.Heos`. По импорту модуля видно, от
чего он зависит на самом деле.

Пишется везде `import Heos.Types` без списка, и в библиотеке, и в тестах.
`Heos.Types` импортирует только `ToParam` и `Json`, поэтому его можно
брать откуда угодно, цикла не будет. Если тип переехал между тремя файлами,
импорты менять не надо.

Рядом с типами лежат три чистые функции, которые знают только о них:
`parsePlayState` в `Player`, `toFound` и `criterionFor` в `Browse`.

## Протокол: как аппарат говорит

| модуль | что в нём | типы |
| -- | -- | -- |
| `Heos.Url` | строка `key=value&…` в обе стороны | `ParamKey`, `UrlPair`, `UrlParam`, `KeyFailure`, `UrlResponse` |
| `Heos.Envelope.Heos` | одна строка JSON от аппарата; `decodePayload`, `fromMessage` вынимают из неё значение, а если не выходит, бросают `ProtocolError` | `Envelope`, `HeosHeader`, `HeosResult`, `HeosError`, `HeosOutcome`, `HeosEvent`, `IncomingEnvelope`, `ProtocolError` |
| `Heos.Command.Heos` | все команды спецификации, одна на конструктор | `Command`, `Range`, `ServiceOption`, `QuickSelectId`, `InputName` |
| `Heos.Command.Avr` | команды порта 23: `PW?`, `PWON`, `PWSTANDBY` | `AvrCommand a` |
| `Heos.Envelope.Avr` | одна строка с порта 23 | `AvrResponse` |

`Command` отправляет: его типам нужен `ToParam`. `Envelope` и `Types`
читают: их типам нужен `FromJSON`. Тип, который и отправляется, и
читается (`PlayState`, `MediaId`), имеет оба экземпляра.

Порт 23 говорит иначе: ASCII-строки до `\r`, без JSON и без `SEQUENCE`,
а события (`MV45`) идут в том же потоке, что и ответы. Поэтому `AvrCommand a`
несёт тип своего ответа: `GetPower :: AvrCommand OnOff`, и `answerOf` в
`Connection.Avr` говорит, какая строка отвечает на какую команду. Разбор
ответа один, второго `case` в хендлере нет.

## Сеть: как до аппарата добраться

| модуль | что в нём | типы |
| -- | -- | -- |
| `Heos.Discovery` | SSDP-поиск | `DiscoveryError` |
| `Heos.Connection.Framing` | байты в строки | `Pending` |
| `Heos.Connection.Types` | записи соединения, его параметры и ошибки | `HeosConnection`, `HeosConnectionParams`, `ConnectionSockets`, `ConnectionProps`, `ConnectionError` |
| `Heos.Connection.Heos` | сокеты, reader, heartbeat, `sendOn`, `readPid` | нет своих |
| `Heos.Connection.Reconnect` | повтор поверх соединения | нет своих |
| `Heos.Connection.Avr` | порт 23: `withAvr`, `sendAvrCommand`, `answerOf` | `AvrConnection`, `AvrConnectionParams`, `AvrConnectionError` |
| `Heos.Connection` | фасад: `withReconnect`, `withAvr`, `sendCommand`, `subscribe` | `HeosConnection` абстрактный |

Порт 23 открывается внутри `withReconnect`, по адресу из `Connection`.
Обрыв любого из двух соединений это `IOException`, и `withReconnect`
поднимает оба заново, вместе с поиском адреса. Параметры едут аргументом:
`withReconnect params` → `reconnecting` → `withConnection`, дальше они уже
внутри `Connection`; у `withAvr` так же, дальше внутри `AvrConnection`.

Плеер не параметр: `withConnection` после запуска reader спрашивает
`get_players` и берёт первый `pid` в `HeosConnection.pid`. Пустой список
это `PlayerNotFound`, одна из `ConnectionError`, и `withReconnect` пробует
снова. `runConnection` отдаёт только `ConnectionProps`: ячейки и потоки, без
разговора с аппаратом, чтобы тесты собирали `HeosConnection` сами.

## Устройство: оба соединения вместе

| модуль | что в нём | типы |
| -- | -- | -- |
| `Heos.Device.Parameters` | настройки устройства целиком | `DeviceParams`, `defaultParams` |
| `Heos.Device` | `withDevice`, `initialize`, `tracker`: два соединения и кэш в одной записи | `Device`, `Catalogue`, `LiveState` |

Входная дверь библиотеки. Пользователь не должен знать, что соединений два и
в каком порядке их открывать: `withDevice params $ \dev -> play dev`, и всё.
Что внутри `Device`, снаружи не видно.

Кэш поделён по тому, кто пишет. `Catalogue` (плееры, источники, критерии
по каждому источнику) заполняется один раз в `initialize` и дальше не
меняется, поэтому лежит в `Device` обычным значением. `LiveState` (что
играет, громкость, состояние) правит поток событий, поэтому он в одной
`TVar`: снимок «что играет и как громко» нужен целым, а писатель один.
`initialize` идёт в порядке из документации: события выключить, запросы,
события включить; запросы по плееру берут `pid` из соединения.

## Домен: что нужно сценариям

| модуль | что в нём | типы |
| -- | -- | -- |
| `Heos.Operations` | операции над `Device`: каталог, воспроизведение, громкость, поиск, очередь, питание | своих нет |

Операции это обычные функции, `Device` первым аргументом. Тип говорит, откуда
ответ. Что берётся из `Catalogue` (`getPlayers`, `getSources`,
`getSearchable`), то чистое: каталог не меняется, пока живёт соединение. Что
читает `LiveState` (`getVolume`, `getPlayState`, `getNowPlaying`), то в `IO`:
это ячейка, которую правит `tracker`. Команды (`play`, `setVolume`, `search`,
`playItem`) уходят на аппарат через `sendCommand`.

Питание идёт по второму аппарату с точки зрения протокола: у колонки HEOS
порта 23 нет, а HEOS не умеет включить усилитель молча. `getPower`, `turnOn`
и `turnOff` берут `dev.avr`; если telnet-линии нет, это `AvrUnavailable`, а
не `AvrNoReply`: усилитель не спрашивали.

Составные операции живут там же. `findSource` выбирает из каталога источник,
который умеет искать нужное, `findMany` ищет в нём, `findOne` берёт первый
результат. Это уже не одна команда протокола, но для вызывающего разницы нет:
та же `Device -> ... -> IO a`. Отдельный модуль сценариев (`Heos.Service`)
был заготовлен и удалён: три функции его не оправдывали. Группы в списке
экспорта (`-- * Playback`, `-- * Search`) дают ту же навигацию без файлов.

`SearchResult` это как аппарат отвечает на поиск, `Found` это что из этого
нужно сценарию. Перевод одного в другое делает `search`, потому что только
она знает `sid` и строку запроса.

Эффектов (`effectful`) здесь больше нет, этап 34b их снял. Интерпретатор,
который реально работал, был один, а подделку в памяти заменил `FakeDevice`
в тестах: он поднимает настоящее соединение через пару сокетов.

## Фасад: что видит пользователь библиотеки

| модуль | что в нём | типы |
| -- | -- | -- |
| `Heos` | реэкспорт `Time`, `Types`, `ToParam`, `Envelope.*`, `Command.*`, `Connection`, `Device.Parameters`, `Device`, `Operations` | своих нет |

Папка там, где файлов по смыслу несколько (`Command`, `Envelope`:
по одному на протокол), а общий модуль над папкой только там, где он что-то
скрывает. `Heos.Connection` остался, потому что его список экспорта короче,
чем у модулей под ним: `HeosConnection` без конструктора, без сокетов. Над
`Command` общего модуля нет: он бы только склеивал, это делает
корневой `Heos`.

`Heos` импортирует всё, поэтому сам он никому внутри библиотеки не нужен и
никем не импортируется: иначе цикл. Им пользуются только потребители:
`FirstTalk`, будущий сервер MCP, при желании тесты. Пишется `import Heos`
без списка, в этом и смысл. Если имя из `Heos` столкнётся с другим импортом,
компилятор скажет `Ambiguous occurrence`; лечится `hiding` или `qualified`.

`FirstTalk` это стенд, первый пользователь библиотеки, а не её часть. Сейчас
лежит в `src/FirstTalk.hs` и экспортируется пакетом; место ему в `app/`
рядом с `Main`, туда же потом пойдёт сервер MCP.

## Как искать, не открывая файлы

- `Cmd+T` в VS Code, набрать имя типа: поиск по символам всего проекта.
- `F12` или `Cmd+клик` на имени: перейти к определению.
- `Shift+F12`: все места, где тип используется.
- В терминале: `grep -rn "^data Found\|^newtype Found" src`.
