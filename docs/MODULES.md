# Карта модулей

Где что лежит и почему именно там. Правило одно: модуль импортирует только
тех, кто стоит выше него в этом документе. Наверху модули, которые не знают
ни о ком; чем ниже, тем больше модуль знает.

Снаружи пакета `heos` видны только девять модулей: `Heos`,
`Heos.Operations`, `Heos.App`, `Heos.Device`, `Heos.Error`, `Heos.Logger`,
`Heos.Time`, `Heos.Types` и `Heos.Internal`. Остальные в `other-modules`:
тесты и опыты берут их содержимое из `Heos.Internal`, а он ничего не обещает
и может измениться в любой версии.

Репозиторий состоит из двух пакетов. `heos/` это библиотека: она говорит с
аппаратом и про MCP не знает, её можно подключить отдельно. `heosd/` это
демон: инструменты агента (`heosd/src/Heosd/Mcp.hs`), программа (`heosd/app/`)
и их тесты; он зависит от библиотеки. Всё, что ниже до раздела про MCP,
лежит в `heos/src/`.

Путь одной просьбы сверху вниз по слоям, на примере «найди трек»:

1. `Heosd.Mcp` получает от агента `heos_search` со словом `track`.
2. `Heos.Operations` ищет (`search`): сам выбирает источник, который это умеет.
3. `Heos.Command.Heos` превращает команду `Search` в строку `heos://browse/search?sid=10&…`.
4. `Heos.Connection.Heos` отправляет строку в сокет и ждёт ответ.
5. `Heos.Envelope.Heos` разбирает JSON ответа, `Heos.Types.Browse` даёт типы результата.

## Основа: ни от кого не зависят

| модуль | что в нём | главное |
| -- | -- | -- |
| `Heos.Time` | время | `toMicros` (сами длительности - `NominalDiffTime` из `time`) |
| `Heos.Json` | два написания булева в JSON аппарата: `"yes"/"no"` и `"true"/"false"` | `yesNo`, `trueFalse` |
| `Heos.Lock` | одно действие за раз: замок держится до конца действия, даже если того, кто его начал, отменили | `oneAtATime` |
| `Heos.Address` | адрес устройства: из текста и обратно | `parseAddress`, `showAddress` |
| `Heos.Url` | строка `key=value&flag&…` в обе стороны | `UrlPair`, `UrlParam`, `decodeQuery`, `lookupParam`, `lookupFlag`, `renderCommandUrl` |
| `Heos.Error` | все исключения библиотеки, по одному типу на слой | `DiscoveryError`, `ConnectionError`, `CommandError`, `AvrError` |
| `Heos.Logger` | журнал: запись с функцией `logAt`, без глобального состояния | `Logger`, `Severity`, `HasLogger`, `newLogger`, `logMsg`, `loggedInfo`, `loggedDebug` |
| `Heos.App` | монада всего приложения: действие, которое читает своё окружение | `App env`, `runApp`, `within` |
| `Heos.ToParam` | как значение пишется в URL и как читается обратно; импортирует только `Url` | класс `ToParam`, `fromParam`, `.=`, `.=?` |

Ошибки собраны в одном модуле, чтобы их мог бросать любой слой и ловить
любой другой, без циклов. Что какая значит:

- `DiscoveryError`: аппарат не нашёлся в сети.
- `ConnectionError`: связь с аппаратом потеряна или её нет (`ConnectionLost`, `NoPlayers`, `Unavailable`…).
- `CommandError`: что стало с отправленной командой: `Refused` (аппарат отказал), `Unreadable` (ответ не разобрать), `NoReply` (молчит), `NowhereToSearch` (искать негде, поиск не отправлен).
- `AvrError`: то же для telnet-линии усилителя.

`HasLogger` достаёт журнал из любого значения, у которого он один:
`loggerOf env`, `loggerOf params`. Сам журнал лежит в параметрах
(`HeosParams`, `AvrParams`), окружения берут его оттуда. Поэтому
`logMsg Warn "link closed"` и `loggedInfo "имя" действие` пишутся без
аргумента-журнала в любом слое: они сами достают его из окружения.

### Одна монада на всё: `App env`

Журнал, параметры и состояние функции не принимают аргументами, а читают
из окружения: `asks (.params.heartbeatDelay)`. Монада одна, окружение у
каждого слоя своё:

| имя | что это | окружение |
| -- | -- | -- |
| `HeosM` | действие внутри HEOS-соединения | `HeosEnv`: сокеты, параметры, общие ячейки |
| `AvrM` | действие на telnet-линии | `AvrEnv`: сокет, канал строк, замок, параметры |
| `DeviceM` | действие над устройством | `DeviceEnv`: `HeosEnv`, `Maybe AvrEnv`, состояние |

Все три это синонимы: `type HeosM = App HeosEnv`. Окружений три, а не
одно, потому что `HeosEnv` существует раньше остальных: читатели и
`savePlayer` работают, когда telnet-линии и состояния ещё нет.

- `runApp env действие` выполняет действие в `IO`. Нужен на краях: в `handleTool`, в коллбэках чужих библиотек, в тестах.
- `within (.heos) действие` выполняет действие нижнего слоя из верхнего: достаёт из окружения его часть. В `Device.Types` это `onHeos`; `onAvr` отдельная функция, потому что telnet-линии может не быть, и ответ у неё `Maybe a`.

## Словарь: типы спецификации HEOS

| модуль | раздел спецификации | типы |
| -- | -- | -- |
| `Heos.Types.System` | 4.1: учётная запись и переключатель | `Credentials`, `Account`, `OnOff` |
| `Heos.Types.Browse` | 4.4: источники, поиск, что из найденного можно играть | `SourceId`, `ContainerId`, `MediaId`, `SearchCriteriaId`, `SearchKind`, `SearchCriterion`, `SearchResult`, `Found`, `Playable`, `QueueMode`, `MusicSource` |
| `Heos.Types.Player` | 4.2 и 4.3: плеер, как и что он играет, очередь | `PlayerId`, `GroupId`, `Player`, `Network`, `PlayState`, `RepeatMode`, `QueueId`, `QueueItem`, `Track` |
| `Heos.Types` | фасад над тремя файлами выше | своих нет |

Тип лежит там, где команды, которые его шлют и получают: кто ищет
`SearchCriterion`, открывает `Browse`. `Player` зависит от `Browse` (в
`Track` есть `sid` и `mid`), остальные двое независимы.

Здесь только слова протокола. Всё, у чего есть хозяин, лежит у хозяина:
параметры соединений в `Device.Parameters`, состояние в `Device.State`,
ошибки в `Error`. `Heos.Types` реэкспортирует только эти три файла и
ничего больше; так `import Heos.Types` не приносит чужих записей с
одинаковыми полями.

Три слова про поиск, которые легко спутать:

- `SearchKind`: что хочет вызывающий (артист, альбом, трек, плейлист). Одно для всех источников, на провод не уходит.
- `SearchCriterion`: строка из таблички одного источника: имя (`"Track"`) и номер.
- `SearchCriteriaId`: сам номер. У каждого источника свои: треки на Tidal это `3`.

Связывает их `criterionFor` в `Browse`: по виду находит номер в табличке.

## Протокол: как аппарат говорит

| модуль | что в нём | главное |
| -- | -- | -- |
| `Heos.Envelope.Heos` | одна строка JSON от аппарата и её разбор | `Envelope`, `HeosHeader`, `HeosEvent`, `classifyEnvelope`, `findError`, `decodePayload`, `fromMessage`, `getAccount` |
| `Heos.Command.Heos` | все команды спецификации, одна на конструктор | `Command a`, `commandParts`, `renderCommand`, `decodeReply` |
| `Heos.Envelope.Avr` | одна строка с порта 23 | `AvrResponse`, `decodeAvrLine` |
| `Heos.Command.Avr` | команды порта 23: `PW?`, `PWON`, `PWSTANDBY` | `AvrCommand a`, `renderAvrCommand` |

`Command a` несёт тип своего ответа: `GetVolume :: PlayerId -> Command Int`.
Две функции разбирают его по разным вопросам:

- `commandParts`: что уходит на провод (путь и параметры).
- `decodeReply`: что взять из ответа (payload, ключ из `message` или ничего).

`classifyEnvelope` делит входящие строки на три вида: событие, «команда ещё
выполняется» и ответ. Успешен ответ или нет, она не решает: это делает тот,
кто ждёт ответа, через `findError`.

Порт 23 говорит иначе: ASCII-строки до `\r`, без JSON и без номеров, а
события идут в том же потоке, что и ответы. Какая строка отвечает на какую
команду, говорит `answerOf` в `Connection.Avr`.

## Параметры

| модуль | что в нём | главное |
| -- | -- | -- |
| `Heos.Device.Parameters` | все настройки в одном месте | `HeosParams`, `AvrParams`, `DeviceParams`, `defaultParams` |

Лежит в папке `Device`, но стоит ниже соединений: они его импортируют.
Причина в том, что вопрос «где настройки» должен иметь один ответ.
`DeviceParams` это пара из двух записей, по одной на соединение; в каждой
лежит и журнал. Значения по умолчанию (порты, таймауты, политика
повторов) в `defaultParams`.

## Сеть: как до аппарата добраться

| модуль | что в нём | главное |
| -- | -- | -- |
| `Heos.Discovery` | поиск аппарата по SSDP | `discover` |
| `Heos.Connection.Framing` | байты в строки, общий цикл чтения сокета | `readLines`, `feedChunk`, `Pending` |
| `Heos.Connection.Heos.Types` | записи HEOS-соединения | `HeosEnv`, `HeosM`, `HeosSockets`, `HeosState`, `Waiting` |
| `Heos.Connection.Heos` | два сокета, читатели, heartbeat, отправка команд | `withConnection`, `sendCommand`, `sendEventCommand`, `subscribe`, `getPlayerId`, `newEnv`, `serving`, `ownerOf` |
| `Heos.Connection.Avr.Types` | запись telnet-линии | `AvrEnv`, `AvrM` |
| `Heos.Connection.Avr` | telnet-линия усилителя | `withAvr`, `sendAvrCommand`, `answerOf` |

HEOS-соединение это два сокета, как советует производитель: по одному идут
события, по другому команды. Что у них общего:

- На каждый сокет свой читатель (`readLines` из `Framing`) и свой heartbeat.
- Команды уходят по одной (`sendLock`). Чей это ответ, решает `ownerOf`: по номеру `SEQUENCE`, а где аппарат его не вернул, по имени команды. Если в ответе назван плеер, он должен быть тем, о котором спрашивали.
- Команда, ответа на которую не дождались, остаётся в списке `waiting`. Если вслед за ней спросили то же самое и пришёл ответ без номера, он может быть на любую из двух. Гадать нельзя: соединение открывается заново.
- Обмен идёт в своём потоке (`oneAtATime`). Если того, кто спросил, отменили, он уходит сразу, а команда остаётся на проводе до ответа, и следующая ждёт.
- После подключения `savePlayer` спрашивает `get_players`, выбирает плеер по `playerName` (или первый) и кладёт его в `state.player`. Дальше его читают `getPlayer` и `getPlayerId`. Пустой список это `NoPlayers`, нет такого имени — `PlayerNotFound`.
- `withConnection` открывает сокеты и делает три шага: `newEnv` создаёт окружение, `serving` запускает читателей и heartbeat рядом с действием, `savePlayer` узнаёт плеер. `newEnv` и `serving` принимают готовые сокеты, поэтому тесты подставляют свои.

`withAvr` остаётся в `IO` и отдаёт коллбэку `Maybe AvrEnv`; `Nothing` это
`avr: false` в настройках. Если порт 23 не открылся или линия оборвалась,
HEOS-сторона работает без неё, команды питания бросают `AvrUnavailable`, а
линия потом открывается сама.

## Устройство: оба соединения и то, что о нём известно

| модуль | что в нём | главное |
| -- | -- | -- |
| `Heos.Device.Types` | записи устройства и переходы между слоями | `DeviceEnv`, `DeviceM`, `DeviceState`, `Catalogue`, `LiveState`, `onHeos`, `onAvr` |
| `Heos.Device.State` | кто читает и обновляет состояние | `initialize`, `eventTracker`, `refreshCatalogue`, `searchable` |
| `Heos.Device.Supervisor` | как устройство живёт: подключение, повтор, надзор | `withSupervised`, `reconnecting` |
| `Heos.Device` | фасад: то, что нужно для подключения | своих нет |

`DeviceEnv` это четыре поля: HEOS-соединение, telnet-линия (может не быть),
ячейка `TVar DeviceState` и замок `queueLock`: следующее в очередь уходит,
когда устройство приняло предыдущее. Состояние состоит из двух частей:

- `Catalogue`, что аппарат собой представляет: плееры, источники, таблички поиска, аккаунт. Читается при старте и перечитывается целиком на события `sources_changed` и `user_changed`.
- `LiveState`, что аппарат делает: трек, громкость, mute, play/pause. Читается при старте, дальше правится событиями плеера.

Обе части пишет `eventTracker`. Каталог может перечитать ещё и `search`,
когда искать негде: при старте сервис мог быть занят. `eventTracker` и
`initialize` работают в `HeosM`: им нужно только HEOS-соединение.
`initialize` идёт в порядке из документации производителя: события
выключить, всё спросить, события включить. Вход в аккаунт делается там же:
сначала `check_account`, и только если аппарат разлогинен, `sign_in` с
логином из параметров.

Жизнь устройства:

- `withSupervised` и `reconnecting` остаются в `IO`: они работают, когда окружения ещё нет, и создают его.
- `reconnecting` подключается и держит связь. Обрыв HEOS-соединения роняет оба, и всё начинается заново с поиска адреса, с паузами по политике повторов. Обрыв telnet-линии HEOS не трогает: она открывается заново сама.
- `withSupervised` запускает это в фоне и даёт вызывающему действие `IO DeviceEnv`: «дай устройство, когда оно на связи». Если связи нет дольше таймаута команды, действие бросает `Unavailable`.

## Операции: что можно сделать с устройством

| модуль | что в нём | группы |
| -- | -- | -- |
| `Heos.Operations` | действия в `DeviceM`, без аргумента-устройства: `setVolume :: Int -> DeviceM ()` | каталог, воспроизведение, громкость, поиск, очередь, питание |

Операции бывают двух видов, и по имени это не видно, только по реализации:

- Читают из состояния (`readState`), аппарат не спрашивают: `getPlayers`, `getSources`, `getNowPlaying`, `getPlayState`, `getVolume`, `getMute`, `getPlayMode`.
- Отправляют команду (`call`, для своего плеера `forPlayer`): `play`, `playAll`, `setVolume`, `search`, `queueNext`, `queueLast`, `showQueue`…

Одно действие — одна функция. Служебное лежит в конце модуля, под чертой
`Internal`, и наружу не выходит.

`search` сам находит источник: по виду (`TrackKind`) `searchable` из
`Heos.Device.State` даёт пары «источник и его номер поиска», для треков на
Tidal это `(10, 3)`, и берётся первая. Если искать негде, `search`
перечитывает каталог и смотрит ещё раз; негде и теперь — `NowhereToSearch`.

`play` и `playAll` сами включают усилитель, ждут, пока музыка заиграет, до
25 секунд, и возвращают, заиграла ли она.

Питание идёт по telnet: HEOS не умеет включить усилитель. `getPower`,
`turnOn`, `turnOff` без telnet-линии бросают `AvrUnavailable`, при `avr: false` или без адреса плеера — `AvrDisabled`, а если она оборвалась, пока ждали ответ, `AvrLineDropped`: команда могла и сработать. Внутренняя
`ensureOn` включает усилитель перед игрой и ошибки telnet проглатывает: это
не повод не играть.

## MCP: что видит агент

Эти модули лежат в пакете `heosd`, не в библиотеке `heos`.

| модуль | что в нём | главное |
| -- | -- | -- |
| `Heosd.Mcp` | инструменты агента и их ответы словами; таймер сна | `HeosTool`, `handleTool`, `serverInfo`, `descriptions`, `stopMusicAt` |
| `Heosd.Config` | форма YAML-файла; каждая секция необязательна; `Seconds` пропускает только положительное число | `Config`, `Seconds` |

Один конструктор `HeosTool` это один инструмент: `heos_status`,
`heos_queue`, `heos_play_music`, `heos_search`, `heos_play_found`,
`heos_transport`, `heos_volume`, `heos_power`, `heos_sleep`,
`heos_play_mode`, `heos_playlists`, `heos_search_radio`,
`heos_play_radio`. `handleTool` это край: он берёт
`DeviceEnv` у `getDevice` и запускает `run tool` через `runApp`. Модуль переводит в обе стороны: аргументы агента в вызовы
`Operations`, а результаты и исключения в текст. Каждое исключение из
`Error` получает фразу, по которой агент поймёт, повторять или нет
(`failures`).

## Фасад библиотеки

| модуль | что реэкспортирует |
| -- | -- |
| `Heos` | `Operations`, `Device`, `App`, `Types`, `Time`, `Error`, `Logger`, а для остальных команд протокола: `Command`, `sendCommand`, `getPlayerId`, `Envelope`, `decodePayload`, `fromMessage` |
| `Heos.Device` | `withSupervised`, настройки, `DeviceEnv` без полей, `DeviceM`, `onHeos` |
| `Heos.Types` | все модули папки `Types` |
| `Heos.Internal` | всё скрытое: `Address`, `Command.*`, `Connection.*`, `Device.*`, `Envelope.*`, `Discovery`, `Json`, `Lock`, `ToParam`, `Url` |

Для потребителей библиотеки: `import Heos` без списка. Внутри библиотеки
ни его, ни `Heos.Internal` никто не импортирует, иначе цикл.

## Программа: `heosd/app/`

| модуль | что в нём |
| -- | -- |
| `Settings` | читает `~/.config/heosd/config.yaml`, накладывает на `defaultParams` (из библиотеки) и `defaultMcpSettings` (из `Heosd.Mcp`), создаёт журнал |
| `Server` | запускает MCP-сервер, через stdio или HTTP, внутри `withSupervised` |
| `Remote` | консольный стенд для ручной проверки; из `Main` сейчас не вызывается |
| `Main` | `loadSettings >>= serve` |

Значения по умолчанию живут в библиотеке (`Device.Parameters`), а не в
`Heosd.Config`: пустой файл это правильный конфиг.

## Тесты: `heos/test/Heos/` и `heosd/test/Heos/`

| спек | что проверяет |
| -- | -- |
| `UrlSpec`, `CommandSpec`, `EnvelopeSpec`, `PayloadSpec` | протокол: строки, команды, разбор ответов и записанных ответов аппарата |
| `FramingSpec` | разрезание потока байт на строки: `splitLines`, `feedChunk` |
| `ConnectionSpec` | HEOS-соединение: читатель, отправка, `ownerOf` |
| `AvrSpec` | telnet-линия и питание |
| `DeviceSpec` | старт, вход в аккаунт, `eventTracker`, `searchable` |
| `ReconnectSpec` | `reconnecting`: обрывы и повторы |
| `OperationsSpec` | операции: что уходит на провод и что читается из состояния |
| `McpSpec` (пакет `heosd`) | инструменты: ответы и ошибки словами, включение усилителя перед игрой |
| `DiscoverySpec`, `LoggerSpec` | поиск в сети, журнал |

`FakeDevice` и `FakeAmp` это помощники, а не спеки. `FakeDevice` — поддельный аппарат на паре сокетов и всё общее для спеков (`withLive`, `sent`, `complaints`, `bounded`, `freePort`). Спеки живут в `IO`, поэтому там же помощники для входа в монаду: `connected` и `connectedAs` поднимают `HeosEnv` на готовых сокетах, `doing` запускает операцию: `withLive replyTo (doing (setVolume 7))`. `FakeAmp` — поддельный усилитель на telnet-линии (`withAmp`, `statefulAmp`).
Библиотека говорит с ним через настоящее соединение. Записанные ответы
живого аппарата лежат в `heos/test/fixtures/`. Тесты `heosd` берут
`FakeDevice`, `FakeAmp` и записанные ответы из библиотеки: помощники через
`hs-source-dirs`, ответы через ссылку `heosd/test/fixtures`.

## Куда класть новое

| что добавляется | куда |
| -- | -- |
| команда HEOS | конструктор в `Command`, ветка в `commandParts`, ветка в `decodeReply`; компилятор напомнит про пропущенную |
| тип из ответа аппарата | `Types.System`, `Types.Player` или `Types.Browse`, по разделу спецификации |
| реакция на событие | ветка в `eventTracker`, при необходимости поле в `LiveState` или `Catalogue` |
| действие над устройством | функция в `DeviceM` в `Operations`, в подходящую группу списка экспорта |
| инструмент агента или его аргумент | `HeosTool` и `run` в `Mcp`, описание в `descriptions` |
| настройка | поле в `Device.Parameters` и значение в `defaultParams`; если её задаёт пользователь, то ещё `Heosd.Config` и `Settings` |
| новый протокол (например, UPnP) | папка `Connection/Upnp` со своим `UpnpEnv` и `type UpnpM = App UpnpEnv`, поле в `DeviceEnv`, вызов из операций через `within (.upnp)`; `Heos.App` не меняется |
| новый модуль библиотеки | `other-modules` в `heos.cabal` и строка в `Heos.Internal`; в `exposed-modules` только то, что нужно снаружи |
| новая ошибка | конструктор в `Error`, фраза для агента в `failures` в `Mcp` |

## Как искать, не открывая файлы

- `Cmd+T` в VS Code, набрать имя: поиск по символам всего проекта.
- `F12` или `Cmd+клик` на имени: перейти к определению.
- `Shift+F12`: все места, где имя используется.
- В терминале: `grep -rn "^data Found\|^newtype Found" src`.
