# Benchmarks

The grammar was compared with Roslyn (.NET 11 SDK, `LanguageVersion.CSharp15`) on the `.cs` files of the
repositories below, each at the commit shown. A file is counted when Roslyn parses it without syntax errors.
Lines and tokens are those of the counted files; tokens are the default-channel tokens of this grammar.

| Group | Repositories | Files | Lines | Tokens |
|---|---|---|---|---|
| [Well-known libraries](#well-known-libraries) | 8 | 4,303 | 760,818 | 3,478,148 |
| [Projects using C# 12 to 14](#projects-using-c-12-to-14) | 5 | 10,558 | 2,185,038 | 11,345,935 |
| [Small projects, 2013 to 2016](#small-projects-2013-to-2016) | 12 | 336 | 36,809 | 232,854 |
| [Small projects, 2008 to 2011](#small-projects-2008-to-2011) | 12 | 802 | 137,960 | 557,148 |
| [Small projects, 2020 to 2024](#small-projects-2020-to-2024) | 12 | 1,707 | 207,886 | 991,281 |
| Total | 49 | 17,706 | 3,328,511 | 16,605,366 |

## Well-known libraries

Widely used .NET libraries.

| Repository | Commit | Files | Lines | Tokens |
|---|---|---|---|---|
| [App-vNext/Polly](https://github.com/App-vNext/Polly/tree/ad7d87bf1c1cee65f4a90f1afb192094111df6eb) | `ad7d87b` | 802 | 107,024 | 517,396 |
| [AutoMapper/AutoMapper](https://github.com/AutoMapper/AutoMapper/tree/79d10deec5881a617c38e7373f354694044bf83d) | `79d10de` | 520 | 66,608 | 363,090 |
| [DapperLib/Dapper](https://github.com/DapperLib/Dapper/tree/b5e17f95e19ab8c10d0287bda1c3f16951c20a5f) | `b5e17f9` | 157 | 26,945 | 139,745 |
| [FluentValidation/FluentValidation](https://github.com/FluentValidation/FluentValidation/tree/5903fa65863ec66dabf10646b9c09b33130a03e8) | `5903fa6` | 219 | 27,051 | 133,953 |
| [Humanizr/Humanizer](https://github.com/Humanizr/Humanizer/tree/4574b93883bf48e3f0f3bca73297054537317ab2) | `4574b93` | 732 | 154,969 | 1,007,665 |
| [JamesNK/Newtonsoft.Json](https://github.com/JamesNK/Newtonsoft.Json/tree/52fa3aef1f2cadcd3a3f874251eddc98d3efbbaa) | `52fa3ae` | 951 | 197,600 | 671,468 |
| [NLog/NLog](https://github.com/NLog/NLog/tree/54ebce298d8e0ef294165866df66125427a6b18e) | `54ebce2` | 705 | 155,475 | 554,271 |
| [serilog/serilog](https://github.com/serilog/serilog/tree/43105b35095337d77f022561a8f2d3db2f9a7937) | `43105b3` | 217 | 25,146 | 90,560 |

## Projects using C# 12 to 14

Projects that use C# 12 to 14 heavily.

| Repository | Commit | Files | Lines | Tokens |
|---|---|---|---|---|
| [CommunityToolkit/dotnet](https://github.com/CommunityToolkit/dotnet/tree/b135626dd54d33b8f05f2ff31591592c004aa848) | `b135626` | 385 | 91,315 | 309,618 |
| [Cysharp/ZLinq](https://github.com/Cysharp/ZLinq/tree/e86c16918ef9f4ff64c56ca3800d23944b6a07e5) | `e86c169` | 583 | 129,256 | 839,857 |
| [dotnet/aspire](https://github.com/dotnet/aspire/tree/51fee893d0793c5497a5aa6c31c8b91365bc0272) | `51fee89` | 6,513 | 1,609,248 | 8,582,780 |
| [dotnet/eShop](https://github.com/dotnet/eShop/tree/f75cb1d7f56b6a65dbe0eb578a3e8317a542d6bd) | `f75cb1d` | 547 | 27,329 | 131,845 |
| [dotnet/extensions](https://github.com/dotnet/extensions/tree/05fd261fcd335807ea0890ba3cfa622064519b53) | `05fd261` | 2,530 | 327,890 | 1,481,835 |

## Small projects, 2013 to 2016

Created 2013 to 2016 (C# 5 and 6), 2 to 30 stars.

| Repository | Commit | Files | Lines | Tokens |
|---|---|---|---|---|
| [cuproPanda/Additional-Joy-Objects](https://github.com/cuproPanda/Additional-Joy-Objects/tree/1f7194606d866177845c79fbb4c690d47c226685) | `1f71946` | 24 | 952 | 4,541 |
| [damienbod/WebApiParameters](https://github.com/damienbod/WebApiParameters/tree/00a5a230f47a2ca7f43e5b181bf581449b3b1ccb) | `00a5a23` | 38 | 3,481 | 13,324 |
| [dialex/PersonalTroller](https://github.com/dialex/PersonalTroller/tree/6082fe9c0251e9f2523b34723b76e6beeef959c7) | `6082fe9` | 3 | 695 | 2,336 |
| [HauntedBees/Blockara](https://github.com/HauntedBees/Blockara/tree/bcffc3bd9c0f72867dc05f15d09abbbf8265b0be) | `bcffc3b` | 85 | 10,690 | 95,861 |
| [JanWichelmann/AoETechTreeTool](https://github.com/JanWichelmann/AoETechTreeTool/tree/eefffbe26dc15b1258f33874a3bb0bf186042ad2) | `eefffbe` | 10 | 4,971 | 34,606 |
| [kmorcinek/tanks](https://github.com/kmorcinek/tanks/tree/69f4d42de90de43aea7c1762c9bb59b725ac32a2) | `69f4d42` | 9 | 298 | 1,029 |
| [Netdex/TouhouCV](https://github.com/Netdex/TouhouCV/tree/311618773f4dbb0b90f5a506d54664064d80d9cd) | `3116187` | 10 | 1,188 | 6,252 |
| [nodoid/AnimatedGif](https://github.com/nodoid/AnimatedGif/tree/bf666dec1e709dee5b44f01926947f8281353903) | `bf666de` | 3 | 339 | 1,189 |
| [RamiAhmed/ApexTeaching](https://github.com/RamiAhmed/ApexTeaching/tree/7e65f906cbce9d733f445de28a243c74e8523c1a) | `7e65f90` | 105 | 5,743 | 20,887 |
| [solah1701/ProceduralPlanets](https://github.com/solah1701/ProceduralPlanets/tree/846b4ab4b52fff18cbc60d961b03c3cca9e3adeb) | `846b4ab` | 19 | 1,590 | 18,195 |
| [syedgakbar/quick-chess](https://github.com/syedgakbar/quick-chess/tree/75739161cb51a3b984ff33aa890eef692091c496) | `7573916` | 23 | 5,519 | 25,643 |
| [ysjiang4869/timedShutdownHelper](https://github.com/ysjiang4869/timedShutdownHelper/tree/405a4da10643cbca31f655afc0b4a92c360193da) | `405a4da` | 7 | 1,343 | 8,991 |

## Small projects, 2008 to 2011

Created 2008 to 2011 (C# 2 to 4), 2 to 40 stars.

| Repository | Commit | Files | Lines | Tokens |
|---|---|---|---|---|
| [artm/ExplodedViews](https://github.com/artm/ExplodedViews/tree/4acab26c096fe185e9fdd74dc05e418bf021078d) | `4acab26` | 50 | 5,146 | 24,773 |
| [cadenza/cadenza](https://github.com/cadenza/cadenza/tree/498b91f8700fa39f90847c8c9b5079af210dbd53) | `498b91f` | 135 | 33,683 | 149,414 |
| [cureos/dictionarylinq](https://github.com/cureos/dictionarylinq/tree/82fb4b03455bd4b906eb55d42c5eac856ec5b926) | `82fb4b0` | 11 | 754 | 4,230 |
| [dbrgn/Clipboard2Image](https://github.com/dbrgn/Clipboard2Image/tree/bca32b7d8faeff2402e39bd377abbf5c6f3bbe8c) | `bca32b7` | 8 | 789 | 3,069 |
| [jesse99/Continuum](https://github.com/jesse99/Continuum/tree/115eeb3a35a091c07235e7dd4db94d719a4d0ae7) | `115eeb3` | 458 | 84,942 | 327,674 |
| [johanburati/stuff](https://github.com/johanburati/stuff/tree/d96634178da3e012f865f1e3985d0a78bbb63ee8) | `d966341` | 29 | 2,193 | 11,224 |
| [JonKruger/HttpInterfaces](https://github.com/JonKruger/HttpInterfaces/tree/c4f5f8ef7cd950d91b47be09295edc5b281083e9) | `c4f5f8e` | 15 | 2,719 | 10,109 |
| [krabicezpapundeklu/Formatting](https://github.com/krabicezpapundeklu/Formatting/tree/387825266e0f58f84c00db7c45676e0f17046c05) | `3878252` | 46 | 4,347 | 11,658 |
| [rickardn/Sandbox](https://github.com/rickardn/Sandbox/tree/24315a4e10843b7d9819e6cfeff75703a29a33df) | `24315a4` | 10 | 574 | 2,165 |
| [sbaer/selcommands](https://github.com/sbaer/selcommands/tree/4bf1824a90dc77e5b78aa10947cc2f3a705bbf0d) | `4bf1824` | 6 | 226 | 1,033 |
| [strider-/NntpClient](https://github.com/strider-/NntpClient/tree/bd7db04268866d7e3a199d77385dfef54922a15f) | `bd7db04` | 28 | 1,802 | 7,373 |
| [tyranid/Sourcey-Jack](https://github.com/tyranid/Sourcey-Jack/tree/779f56bcf08555243e604d798e8dc2fb9c330096) | `779f56b` | 6 | 785 | 4,426 |

## Small projects, 2020 to 2024

Created 2020 to 2024, 1 to 10 stars.

| Repository | Commit | Files | Lines | Tokens |
|---|---|---|---|---|
| [guibranco/dotnet-aicommitmessage](https://github.com/guibranco/dotnet-aicommitmessage/tree/c18ab22578c80d4ca6aac79144a7328b982f689b) | `c18ab22` | 28 | 3,478 | 8,968 |
| [ktsu-dev/BuildMonitor](https://github.com/ktsu-dev/BuildMonitor/tree/639c8e513a471de13a5e0b89ba6e693d4ef65a0e) | `639c8e5` | 56 | 10,267 | 49,897 |
| [l1em1on1/social-tennis](https://github.com/l1em1on1/social-tennis/tree/90066f6104279bf623706d5e97c3d67f1417c084) | `90066f6` | 162 | 10,888 | 58,853 |
| [mwangi-samuel/UserIdentity](https://github.com/mwangi-samuel/UserIdentity/tree/6f402407bd1ef31648724d58ec713e8dfe0db479) | `6f40240` | 250 | 26,236 | 152,456 |
| [nefarius/AppVeyorArtifactsReceiver](https://github.com/nefarius/AppVeyorArtifactsReceiver/tree/4ec2ce5e0d97e0fe893750344ce50fdd0886466f) | `4ec2ce5` | 34 | 4,289 | 20,541 |
| [Sichii/ALClientCS](https://github.com/Sichii/ALClientCS/tree/0c120e20c38bc320d3e73244baed0ec6dc5bdebf) | `0c120e2` | 506 | 83,898 | 325,035 |
| [sir-gon/algorithm-exercises-csharp](https://github.com/sir-gon/algorithm-exercises-csharp/tree/ae06356206029871348e070e0dbc0c3afbb7255e) | `ae06356` | 75 | 3,467 | 13,957 |
| [sponsorkit/sponsorkit.io](https://github.com/sponsorkit/sponsorkit.io/tree/5aa6a3cf5dbab99117d753fe4166fc6441fc32c8) | `5aa6a3c` | 27 | 5,426 | 36,341 |
| [Testably/aweXpect.Testably](https://github.com/Testably/aweXpect.Testably/tree/7e2d10ed549c8973660d49a258eb96e05fec41c8) | `7e2d10e` | 284 | 38,941 | 213,615 |
| [usausa/template-wpf](https://github.com/usausa/template-wpf/tree/bacd5e28306c65c6be78ab674e918bcbe990e168) | `bacd5e2` | 267 | 19,135 | 102,451 |
| [Vapok/ConsoleBuddy](https://github.com/Vapok/ConsoleBuddy/tree/7d668902afc74891c31b18d9b8647a542915c294) | `7d66890` | 5 | 481 | 2,104 |
| [Vapok/ShieldMeBruh](https://github.com/Vapok/ShieldMeBruh/tree/41960ac8e286e5b7121fa671d95c1d205a2e1f1d) | `41960ac` | 13 | 1,380 | 7,063 |
