# Documentação do Backend - MatchMaker API

## Visão Geral

O backend do MatchMaker é uma API REST construída em Haskell usando o framework Servant. A API gerencia campeonatos esportivos, times, cidades e partidas, com lógica avançada para geração de calendários, otimização de viagens e validação de restrições.

## Tecnologias Principais

- **Haskell**: Linguagem funcional pura
- **Servant**: Framework web type-safe
- **SQLite**: Banco de dados (via Database.Storage)
- **Warp**: Servidor HTTP
- **Aeson**: Serialização JSON

## Estrutura do Projeto

```
Backend/src/
├── Main.hs                 # Ponto de entrada da aplicação
├── API/                    # Camada de API REST
│   ├── Server.hs          # Definição de rotas e servidor
│   ├── Handlers.hs        # Handlers das requisições
│   └── Types.hs           # DTOs (Data Transfer Objects)
├── Core/                   # Lógica de negócio principal
│   ├── MatchGenerator.hs  # Geração de partidas
│   ├── RoundGenerator.hs  # Geração de rodadas
│   ├── DateGenerator.hs   # Agendamento de datas
│   ├── KnockoutGenerator.hs # Geração mata-mata
│   ├── GroupGenerator.hs  # Geração fase de grupos
│   └── Simulator.hs       # Simulação e classificação
├── Database/               # Camada de persistência
│   ├── Schema.hs          # Inicialização do banco
│   ├── Storage.hs         # Operações de armazenamento
│   └── Queries.hs         # Interface de consultas
├── Types/                  # Tipos de dados
│   ├── DataTypes.hs       # Tipos principais
│   └── Restrictions.hs    # Restrições de campeonato
├── Validation/             # Validações
│   └── RoundValidator.hs  # Validação de rodadas
└── Geography/              # Geografia e distâncias
    └── Distance.hs         # Cálculo de distâncias
```

## Endpoints da API

### Cidades (`/api/cities`)
- `GET /api/cities` - Lista todas as cidades
- `POST /api/cities` - Cria uma cidade
- `DELETE /api/cities/:cityId` - Deleta uma cidade

### Times (`/api/teams`)
- `GET /api/teams` - Lista todos os times
- `POST /api/teams` - Cria um time
- `DELETE /api/teams/:teamId` - Deleta um time

### Campeonatos (`/api/championships`)
- `GET /api/championships` - Lista todos os campeonatos
- `POST /api/championships` - Cria um campeonato

### Partidas (`/api/matches`)
- `GET /api/matches/:championshipId` - Lista partidas de um campeonato
- `POST /api/matches` - Gera partidas para um campeonato
- `PUT /api/matches/:championshipId/:matchId` - Atualiza placar de uma partida

## Formatos de Campeonato

### 1. Pontos Corridos (League)
- **Turno Único**: Cada time joga uma vez contra os demais
- **Turno e Returno**: Cada time joga duas vezes (casa e fora)
- Geração automática de rodadas
- Otimização de distâncias de viagem

### 2. Mata-Mata (Knockout)
- Geração automática baseada no número de times
- Fases: Oitavas, Quartas, Semi-Final, Final
- Suporte a prorrogação e pênaltis

### 3. Grupos + Mata-Mata (Groups)
- Fase de grupos com classificação
- Avanço automático para mata-mata
- Top 2 de cada grupo se classificam

## Lógica de Geração de Partidas

### Pontos Corridos
1. Gera estoque de partidas (cada confronto uma vez)
2. Embaralha partidas aleatoriamente
3. Gera turno completo respeitando restrições
4. Agenda partidas com intervalo de dias
5. Otimiza ordem para minimizar distâncias
6. Se turno e returno, adiciona partidas de volta

### Mata-Mata
1. Embaralha times aleatoriamente
2. Determina fase baseada no número de times
3. Gera confrontos da primeira fase
4. Próximas fases geradas conforme avanço

### Grupos
1. Distribui times em grupos
2. Gera partidas dentro de cada grupo (turno único)
3. Distribui partidas em rodadas

## Restrições de Campeonato

O sistema valida rodadas baseado em:

1. **Conflito**: Times da mesma cidade não jogam no mesmo dia
2. **Sequência**: Limite de jogos consecutivos em casa/fora
3. **Geografia**: Limite de distância acumulada em rodadas consecutivas
4. **Repetição**: Time não pode jogar duas vezes na mesma rodada

## Otimização de Viagens

O sistema otimiza a ordem das partidas para minimizar:
- Distâncias percorridas pelos times
- Viagens longas consecutivas
- Acúmulo de fadiga

Usa algoritmo guloso baseado em grafo de distâncias entre cidades.

## Cálculo de Distâncias

Utiliza fórmula de Haversine para calcular distâncias geodésicas entre cidades baseado em coordenadas (latitude, longitude).

## Banco de Dados

O sistema usa armazenamento em memória (via `Database.Storage`) que:
- Inicializa com todas as capitais brasileiras
- Mantém dados durante execução
- Perde dados ao reiniciar servidor

## Compilação e Execução

```bash
# Compilar
stack build

# Executar
stack exec matchmaking-api

# Ou com cabal
cabal build
cabal run
```

O servidor inicia na porta 8080.

## CORS

A API está configurada para aceitar requisições de qualquer origem (CORS habilitado) para facilitar desenvolvimento.

## Dependências Principais

- `servant`: Framework web
- `servant-server`: Servidor HTTP
- `warp`: Servidor HTTP de alto desempenho
- `aeson`: Serialização JSON
- `text`: Manipulação de texto
- `uuid`: Geração de IDs
