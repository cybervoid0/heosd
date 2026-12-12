# Карта модулей

Где что лежит и почему именно там. Правило одно: модуль импортирует только
тех, кто стоит выше него в этом документе. Наверху модули, которые не знают
ни о ком; чем ниже, тем больше модуль знает.

Путь одной просьбы сверху вниз по слоям, на примере «найди трек»:

1. `Heos.Mcp` получает от агента `heos_search` со словом `track`.
2. `Heos.Operations` выбирает, где искать (`whereToSearch`), и ищет (`search`).
3. `Heos.Command.Heos` превращает команду `Search` в строку `heos://browse/search?sid=10&…`.
4. `Heos.Connection.Heos` отправляет строку в сокет и ждёт ответ.
5. `Heos.Envelope.Heos` разбирает JSON ответа, `Heos.Types.Browse` даёт типы результата.

## Основа: ни от кого не зависят

| модуль | что в нём | главное |
| -- | -- | -- |
| `Heos.Time` | время | `Seconds`, `toMicros` |
| `Heos.Json` | два написания булева в JSON аппарата: `"yes"/"no"` и `"true"/"false"` | `yesNo`, `trueFalse` |
| `Heos.Url` | строка `key=value&flag&…` в обе стороны | `UrlPair`, `UrlParam`, `decodeQuery`, `lookupParam`, `lookupFlag`, `renderCommandUrl` |
| `Heos.Error` | все исключения библиотеки, по одному типу на слой | `DiscoveryError`, `ConnectionError`, `CommandError`, `AvrError` |
| `Heos.Logger` | журнал: запись с функцией `logAt`, без глобального состояния | `Logger`, `Severity`, `HasLogger`, `newLogger`, `loggedInfo`, `loggedDebug` |
| `Heos.ToParam` | как значение пишется в URL и как читается обратно; импортирует только `Url` | класс `ToParam`, `fromParam`, `.=`, `.=?` |

Ошибки собраны в одном модуле, чтобы их мог бросать любой слой и ловить
любой другой, без циклов. Что какая значит:

- `DiscoveryError`: аппарат не нашёлся в сети.
- `ConnectionError`: связь с аппаратом потеряна или её нет (`ConnectionLost`, `NoPlayers`, `Unavailable`…).
- `CommandError`: что стало с отправленной командой: `Refused` (аппарат отказал), `Unreadable` (ответ не разобрать), `NoReply` (молчит).
- `AvrError`: то же для telnet-линии усилителя.

`HasLogger` достаёт журнал из любого значения, у которого он один:
`loggerOf conn`, `loggerOf params`. Благодаря ему не нужно импортировать
поля трёх вложенных записей, чтобы написать в лог.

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
| `Heos.Device.Parameters` | все настройки в одном месте | `HeosConnectionParams`, `AvrConnectionParams`, `DeviceParams`, `defaultParams` |

Лежит в папке `Device`, но стоит ниже соединений: они его импортируют.
Причина в том, что вопрос «где настройки» должен иметь один ответ.
`DeviceParams` это пара из двух записей, по одной на соединение; значения
по умолчанию (порты, таймауты, политика повторов) в `defaultParams`.

## Сеть: как до аппарата добраться

| модуль | что в нём | главное |
| -- | -- | -- |
| `Heos.Discovery` | поиск аппарата по SSDP | `discover` |
| `Heos.Connection.Framing` | байты в строки, общий цикл чтения сокета | `readLines`, `feedChunk`, `Pending` |
| `Heos.Connection.Types` | записи HEOS-соединения | `HeosConnection`, `ConnectionSockets`, `ConnectionProps`, `Waiting` |
| `Heos.Connection.Heos` | два сокета, читатели, heartbeat, отправка команд | `withConnection`, `sendCommand`, `sendEventCommand`, `subscribe`, `runConnection`, `findBox` |
| `Heos.Connection.Avr` | telnet-линия усилителя | `withAvr`, `sendAvrCommand`, `AvrConnection`, `answerOf` |

HEOS-соединение это два сокета, как советует производитель: по одному идут
события, по другому команды. Что у них общего:

- На каждый сокет свой читатель (`readLines` из `Framing`) и свой heartbeat.
- Команды уходят по одной (`sendLock`). Ответ находит ждущего через `findBox`: по номеру `SEQUENCE`, а где аппарат его не вернул, по имени команды.
- Плеер не параметр: после подключения `readPid` спрашивает `get_players` и берёт первого. Пустой список это `NoPlayers`.
- `runConnection` принимает готовые сокеты, поэтому тесты подставляют свои.

`withAvr` отдаёт `Maybe AvrConnection`: если порт 23 не открылся, это
`Nothing`, и HEOS-сторона работает без него.

## Устройство: оба соединения и то, что о нём известно

| модуль | что в нём | главное |
| -- | -- | -- |
| `Heos.Device.State` | что известно об аппарате и кто это обновляет | `DeviceState`, `Catalogue`, `LiveState`, `initialize`, `eventTracker` |
| `Heos.Device.Device` | как устройство живёт: подключение, повтор, надзор | `Device`, `withSupervised`, `reconnecting` |
| `Heos.Device` | фасад над `Device`, `State` и `Parameters` | своих нет |

`Device` это три поля: HEOS-соединение, telnet-линия (может не быть) и
ячейка `TVar DeviceState`. Состояние состоит из двух частей:

- `Catalogue`, что аппарат собой представляет: плееры, источники, таблички поиска, аккаунт. Читается при старте и перечитывается целиком на события `sources_changed` и `user_changed`.
- `LiveState`, что аппарат делает: трек, громкость, mute, play/pause. Читается при старте, дальше правится событиями плеера.

Обе части пишет один поток, `eventTracker`. `initialize` идёт в порядке из
документации производителя: события выключить, всё спросить, события
включить. Вход в аккаунт делается там же: сначала `check_account`, и
только если аппарат разлогинен, `sign_in` с логином из параметров.

Жизнь устройства:

- `reconnecting` подключается и держит связь. Обрыв любого из соединений роняет оба, и всё начинается заново с поиска адреса, с паузами по политике повторов.
- `withSupervised` запускает это в фоне и даёт вызывающему действие `IO Device`: «дай устройство, когда оно на связи». Если связи нет дольше таймаута команды, действие бросает `Unavailable`.

## Операции: что можно сделать с устройством

| модуль | что в нём | группы |
| -- | -- | -- |
| `Heos.Operations` | обычные функции, `Device` первым аргументом | каталог, воспроизведение, громкость, поиск, очередь, питание |

Операции бывают двух видов, и по имени это не видно, только по реализации:

- Читают из состояния, аппарат не спрашивают: `getPlayers`, `getSources`, `getNowPlaying`, `getPlayState`, `getVolume`, `getMute`, `whereToSearch`.
- Отправляют команду: `play`, `setVolume`, `search`, `playItem`, `enqueue`, `showQueue`…

Поиск идёт в два шага. `whereToSearch` по виду (`TrackKind`) отдаёт пару
«источник и его номер поиска», для треков на Tidal это `(10, 3)`, или
`Nothing`, если искать негде. `search` с этой парой отправляет команду.
Взять номер больше неоткуда, поэтому вызвать `search` для источника,
который искать не умеет, не получится.

Питание идёт по telnet: HEOS не умеет включить усилитель. `getPower`,
`turnOn`, `turnOff` без telnet-линии бросают `AvrUnavailable`. `ensureOn`
включает усилитель перед игрой и ошибки telnet проглатывает: это не повод
не играть.

## MCP: что видит агент

| модуль | что в нём | главное |
| -- | -- | -- |
| `Heos.Mcp` | инструменты агента и их ответы словами | `HeosTool`, `handleTool`, `serverInfo`, `descriptions` |

Один конструктор `HeosTool` это один инструмент: `heos_status`,
`heos_queue`, `heos_play_music`, `heos_search`, `heos_transport`,
`heos_volume`. Модуль переводит в обе стороны: аргументы агента в вызовы
`Operations`, а результаты и исключения в текст. Каждое исключение из
`Error` получает фразу, по которой агент поймёт, повторять или нет
(`failures`).

## Фасад библиотеки

| модуль | что реэкспортирует |
| -- | -- |
| `Heos` | `Types`, `Command.*`, `Envelope.*`, `Error`, `Logger`, `Time`, `ToParam`, `Device`, `Operations` и `lookupParam` |

Для потребителей библиотеки: `import Heos` без списка. Внутри библиотеки
его никто не импортирует, иначе цикл. В фасад не входят `Connection.*`,
`Discovery`, `Url`, `Json` (внутренняя кухня) и `Mcp` (его берёт только
сервер).

Фасады устроены одинаково: каждый реэкспортирует только модули своей папки
(`Heos.Types`, `Heos.Device`) либо всю библиотеку (`Heos`). Над `Command`,
`Envelope` и `Connection` фасадов нет.

## Программа: `app/`

| модуль | что в нём |
| -- | -- |
| `Config` | форма YAML-файла; каждая секция необязательна |
| `Settings` | читает `~/.config/heosd/config.yaml`, накладывает на `defaultParams` и `defaultMcpSettings`, создаёт журнал |
| `Server` | запускает MCP-сервер по HTTP поверх `withSupervised` |
| `Remote` | консольный стенд для ручной проверки; из `Main` сейчас не вызывается |
| `Main` | `loadSettings >>= serve` |

Значения по умолчанию живут в библиотеке (`Device.Parameters`), а не в
`Config`: пустой файл это правильный конфиг.

## Тесты: `test/Heos/`

| спек | что проверяет |
| -- | -- |
| `UrlSpec`, `CommandSpec`, `EnvelopeSpec`, `PayloadSpec` | протокол: строки, команды, разбор ответов и записанных ответов аппарата |
| `FramingSpec` | разрезание потока байт на строки: `splitLines`, `feedChunk` |
| `ConnectionSpec` | HEOS-соединение: читатель, отправка, `findBox` |
| `AvrSpec` | telnet-линия и питание |
| `DeviceSpec` | старт, вход в аккаунт, `eventTracker`, `searchable` |
| `ReconnectSpec` | `reconnecting`: обрывы и повторы |
| `OperationsSpec` | операции: что уходит на провод и что читается из состояния |
| `McpSpec` | инструменты: ответы и ошибки словами, включение усилителя перед поиском |
| `DiscoverySpec`, `LoggerSpec` | поиск в сети, журнал |

`FakeDevice` и `FakeAmp` это помощники, а не спеки. `FakeDevice` — поддельный аппарат на паре сокетов и всё общее для спеков (`withLive`, `sent`, `complaints`, `bounded`, `freePort`). `FakeAmp` — поддельный усилитель на telnet-линии (`withAmp`, `statefulAmp`).
Библиотека говорит с ним через настоящее соединение. Записанные ответы
живого аппарата лежат в `test/fixtures/`.

## Куда класть новое

| что добавляется | куда |
| -- | -- |
| команда HEOS | конструктор в `Command`, ветка в `commandParts`, ветка в `decodeReply`; компилятор напомнит про пропущенную |
| тип из ответа аппарата | `Types.System`, `Types.Player` или `Types.Browse`, по разделу спецификации |
| реакция на событие | ветка в `eventTracker`, при необходимости поле в `LiveState` или `Catalogue` |
| действие над устройством | функция в `Operations`, в подходящую группу списка экспорта |
| инструмент агента или его аргумент | `HeosTool` и `run` в `Mcp`, описание в `descriptions` |
| настройка | поле в `Device.Parameters` и значение в `defaultParams`; если её задаёт пользователь, то ещё `Config` и `Settings` |
| новая ошибка | конструктор в `Error`, фраза для агента в `failures` в `Mcp` |

## Как искать, не открывая файлы

- `Cmd+T` в VS Code, набрать имя: поиск по символам всего проекта.
- `F12` или `Cmd+клик` на имени: перейти к определению.
- `Shift+F12`: все места, где имя используется.
- В терминале: `grep -rn "^data Found\|^newtype Found" src`.
