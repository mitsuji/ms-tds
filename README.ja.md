# ms-tds: TDS Protocol implemented in Haskell

このライブラリは Microsoft SQL Server / Azure SQL で使用されている TDS (Tabular Data Stream) プロトコルの Haskell による実装です。

[mssql-simple](https://github.com/mitsuji/mssql-simple) のプロトコル層です。
通常のアプリケーションでは mssql-simple (または HDBC-mssql / persistent-mssql) を使ってください。
ms-tds を直接使うのは、メッセージそのものを扱いたいとき (独自クライアント、プロキシ、プロトコルツール、テストなど) です。

**ドキュメント:** <https://mitsuji.github.io/mssql-simple/ja/ms-tds.html>
([English](https://mitsuji.github.io/mssql-simple/ms-tds.html))


## 特徴

* ODBC 非依存、Haskell だけで実装

* [binary](https://hackage.haskell.org/package/binary)
  パッケージ対応のデータ型として実装 (`Data.Binary.Put` / `Data.Binary.Get`)

* TDS 7.1 - 7.4 (SQL Server 2000 SP1 以降、Azure SQL)。
  mssql-simple は既定で TDS 7.4 (SQL Server 2012 以降) を要求

* ログイン時のみの TLS、接続全体の TLS、TDS 8.0 の strict 暗号化
  (`Database.Tds.Transport`)

* FeatureExt 付きの LOGIN7、FEDAUTH (Microsoft Entra ID のアクセストークン)

* SQL バッチと RPC リクエスト (ALL_HEADERS、テーブル値パラメーター)、ATTENTION (キャンセル)、
  バルクロード (`INSERT BULK`)

* 応答のトークンストリーム。まとめて読むことも、パケット単位・トークン単位で読むこと (ストリーミング) もできます

* PLP (`varchar(max)` など)、`xml`、`sql_variant`、
  `date` / `time` / `datetime2` / `datetimeoffset`、`money`、`decimal` などのデータ型。
  非 Unicode 文字列は照合順序のコードページでデコード

* SQL Server 2022 と Azure SQL Database でテスト (mssql-simple の CI を通じて)


## 未実装

* クライアントメッセージのデコード: `getLogin7`、`getSqlBatch`、`getRpcRequest`
  (サーバーを実装する場合に必要)

* トークンストリームのエンコード: `putTokenStreams`

* ALTMETADATA / ALTROW トークン (`COMPUTE BY`。SQL Server 2012 で廃止)

* MARS、SSPI (Windows 統合認証)、分散トランザクション


## 関連プロジェクト

* [mssql-simple](https://github.com/mitsuji/mssql-simple)
  : Haskell で実装された SQL Server クライアントライブラリ

* [mssql-simple-entra](https://github.com/mitsuji/mssql-simple/tree/master/mssql-simple-entra)
  : mssql-simple の Microsoft Entra ID 認証

* [HDBC-mssql](https://github.com/mitsuji/HDBC-mssql)
  : HDBC ドライバー (HRR からも利用)

* [persistent-mssql](https://github.com/mitsuji/persistent-mssql)
  : persistent バックエンド

* [mssql-simple-example](https://github.com/mitsuji/mssql-simple-example)
  : mssql-simple の使用例
