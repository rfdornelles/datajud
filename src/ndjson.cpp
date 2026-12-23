#include <Rcpp.h>
#include <rapidjson/document.h>
#include <rapidjson/stringbuffer.h>
#include <rapidjson/writer.h>
#include <cmath>
#include <cstring>
#include <limits>

namespace {
// jsonlite grava 1.0 como 1. Preserve o tipo relido em páginas antigas.
void normalizar_numeros(rapidjson::Value& valor, unsigned profundidade = 0) {
    if (profundidade > 256) {
        Rcpp::stop("JSON com aninhamento excessivo.");
    }
    if (valor.IsDouble()) {
        double numero = valor.GetDouble();
        if (numero == std::trunc(numero) &&
            std::abs(numero) <= std::numeric_limits<int>::max()) {
            valor.SetInt(static_cast<int>(numero));
        }
    } else if (valor.IsObject()) {
        for (auto& campo : valor.GetObject()) {
            normalizar_numeros(campo.value, profundidade + 1);
        }
    } else if (valor.IsArray()) {
        for (auto& item : valor.GetArray()) {
            normalizar_numeros(item, profundidade + 1);
        }
    }
}
}

// [[Rcpp::export]]
Rcpp::RawVector pagina_ndjson_cpp(const Rcpp::RawVector& corpo, int quantidade) {
    rapidjson::Document documento;
    documento.Parse<rapidjson::kParseValidateEncodingFlag |
                    rapidjson::kParseFullPrecisionFlag |
                    rapidjson::kParseIterativeFlag>(
        reinterpret_cast<const char*>(corpo.begin()), corpo.size());
    if (documento.HasParseError() || !documento.IsObject() ||
        !documento.HasMember("hits") || !documento["hits"].IsObject() ||
        !documento["hits"].HasMember("hits") ||
        !documento["hits"]["hits"].IsArray()) {
        Rcpp::stop("Resposta JSON incompatível com a coleta.");
    }
    auto hits = documento["hits"]["hits"].GetArray();
    if (quantidade < 1 || static_cast<unsigned>(quantidade) > hits.Size()) {
        Rcpp::stop("Quantidade de registros incompatível com a resposta.");
    }
    rapidjson::StringBuffer buffer;
    for (int i = 0; i < quantidade; ++i) {
        Rcpp::checkUserInterrupt();
        normalizar_numeros(hits[i]);
        rapidjson::Writer<rapidjson::StringBuffer> escritor(buffer);
        if (!hits[i].Accept(escritor)) {
            Rcpp::stop("Falha ao serializar registro NDJSON.");
        }
        buffer.Put('\n');
    }
    const auto inicio = reinterpret_cast<const Rbyte*>(buffer.GetString());
    Rcpp::RawVector saida(Rcpp::no_init(buffer.GetSize()));
    std::memcpy(saida.begin(), inicio, buffer.GetSize());
    return saida;
}
