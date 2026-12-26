#include <jvmti.h>

#include <csignal>
#include <execinfo.h>
#include <unistd.h>
#include <string.h>

#include <map>
#include <mutex>
#include <unordered_map>
#include <unordered_set>
#include <vector>

#include <algorithm>
#include <iostream>
#include <fstream>
#include <boost/iostreams/filtering_stream.hpp>
#include <boost/iostreams/filter/gzip.hpp>
#include <filesystem>

#include <string_view>

using namespace std::string_view_literals;

static jvmtiEnv *jvmti = NULL;
static char *call_graph_file_name = NULL;
static bool edges_mode = false; // see MethodEntryEdges
jthrowable stack_overflow_throwable;
jmethodID methodHandleNativesLinkCallSite;
static std::unordered_map<std::string, std::string> closure_renaming;

struct Method {
    const jmethodID method_id;

    Method(jmethodID method_id): method_id(method_id) {
    }

    void to_json(jvmtiEnv *jvmti, boost::iostreams::filtering_ostream& out) const {

        std::string name;
        std::string declaringClass;
        std::string returnType;
        std::vector<std::string> parameterTypes;

        jclass cls;
        int err;
        if ((err = jvmti->GetMethodDeclaringClass(method_id, &cls)) != JVMTI_ERROR_NONE)
            throw std::runtime_error("cannot get declaring class: error "+std::to_string(err));

        char* className;
        char* generic;
        if ((err = jvmti->GetClassSignature(cls, &className, NULL)) != JVMTI_ERROR_NONE)
            throw std::runtime_error("cannot get class: error "+std::to_string(err));
        declaringClass = std::string(className);
        jvmti->Deallocate((unsigned char*) className);

        if (closure_renaming.contains(declaringClass))
            declaringClass = "L" + closure_renaming[declaringClass] + ";";

        char *methodName;
        char *sig;
        jvmti->GetMethodName(method_id, &methodName, &sig, NULL);
        name = std::string(methodName);
        std::string signature = std::string(sig);
        jvmti->Deallocate((unsigned char*) methodName);
        jvmti->Deallocate((unsigned char*) sig);

        returnType = signature.substr(signature.find(")") + 1);
        std::string parameterString = signature.substr(1, signature.find(")") - 1);

        std::string currentParameter = "";
        while (! parameterString.empty()) {
            if (parameterString.starts_with("L")) {
                int pos = parameterString.find(";");
                currentParameter += parameterString.substr(0, pos + 1);
                parameterTypes.push_back(currentParameter);
                currentParameter = "";
                parameterString.erase(0,pos+1);
            } else if (parameterString.starts_with("[")) {
                currentParameter += "[";
                parameterString.erase(0,1);
            } else {
                currentParameter += parameterString.substr(0, 1);
                parameterTypes.push_back(currentParameter);
                currentParameter = "";
                parameterString.erase(0,1);
            }
        }

        out << "{"sv;
        out << "\"declaringClass\": \""sv << declaringClass << "\","sv;
        out << "\"name\": \""sv << name << "\","sv;
        out << "\"returnType\": \""sv << returnType << "\","sv;
        out << "\"parameterTypes\": ["sv;
        bool first = true;
        for (const auto& parameter : parameterTypes) {
            if (!first) out << ", "sv;
            out << "\""sv << parameter << "\""sv;
            first = false;
        }
        out << "]"sv;
        out << "}"sv;
    }
};

struct method_hash {
    size_t operator()(const Method& method) const noexcept {
        return reinterpret_cast<size_t>(method.method_id);
    }
};

struct method_equals {
    bool operator()(const Method& lhs, const Method& rhs) const {
        return lhs.method_id == rhs.method_id;
    }
};

std::unordered_set<Method, method_hash, method_equals> method_pool;

struct Call_Site {
    const Method* method;
    const jlocation location;

    Call_Site(jmethodID m, jlocation location)
        : method(&(*method_pool.insert(Method(m)).first)),
          location(location)
    {
    }

    void to_json(jvmtiEnv *jvmti, boost::iostreams::filtering_ostream& out) const {
        jint lntEntries;
        jint lineNumber;
        jvmtiLineNumberEntry* lineNumbers = NULL;
        if (jvmti->GetLineNumberTable(method->method_id, &lntEntries, &lineNumbers) == JVMTI_ERROR_NONE) {
            lineNumber = lineNumbers[0].line_number;
            for (int i = 1; i < lntEntries; i++) {
                if (location < lineNumbers[i].start_location) {
                    break;
                }
                lineNumber = lineNumbers[i].line_number;
            }
        } else {
            lineNumber = -1;
        }
        if (lineNumbers != NULL) jvmti->Deallocate((unsigned char*)lineNumbers);

        jlocation pc = location;

        out << "{"sv;
        out << "\"method\": \""sv << method << "\","sv;
        out << "\"line\": "sv << lineNumber << ","sv;
        out << "\"pc\": "sv << pc;
        out << "}"sv;
    }
};

struct Call_Site_Hash {
    size_t operator()(const Call_Site& callSite) const noexcept {
        size_t seed = reinterpret_cast<size_t>(callSite.method);
        seed ^= callSite.location + 0x9e3779b9 + (seed << 6) + (seed >> 2);
        return seed;
    }
};

struct Call_Site_Equals {
    bool operator()(const Call_Site& lhs, const Call_Site& rhs) const {
        return lhs.method->method_id == rhs.method->method_id && lhs.location == rhs.location;
    }
};

struct Call_Site_Pointer_Hash {
    size_t operator()(const Call_Site* callSite) const noexcept {
        return reinterpret_cast<size_t>(callSite);
    }
};

struct Call_Site_Pointer_Equals {
    bool operator()(const Call_Site* lhs, const Call_Site* rhs) const {
        return lhs == rhs;
    }
};

std::unordered_set<Call_Site, Call_Site_Hash, Call_Site_Equals> call_site_pool;

struct Call_Tree {
    struct Node {
        const Call_Site* call_site;
        std::size_t first_child;
        std::size_t next_sibling;
    };
    std::vector<Node> nodes;

    static constexpr std::size_t null_idx = static_cast<std::size_t>(-1);

    Call_Tree() {
        nodes.reserve(10000000);
        nodes.push_back(Node{nullptr, null_idx, null_idx});
    }

    void add_stack_trace(jvmtiEnv *jvmti, jvmtiFrameInfo* stack_frames, jint stack_size) {
        std::size_t current_idx = 0; // Start at the root node index

        for (int i = stack_size - 1; i >= 0; i--) {
            // 1. Retrieve or insert Call_Site from the global pool
            auto [it, _inserted] = call_site_pool.insert(Call_Site(stack_frames[i].method, stack_frames[i].location));
            const Call_Site* topmost = &(*it);

            // 2. Search among the direct children of the current node
            std::size_t child_idx = nodes[current_idx].first_child;
            std::size_t prev_sibling_idx = null_idx;
            bool found = false;

            while (child_idx != null_idx) {
                if (nodes[child_idx].call_site == topmost) {
                    found = true;
                    break; // Node exists; step into it
                }
                prev_sibling_idx = child_idx;
                child_idx = nodes[child_idx].next_sibling;
            }

            // 3. If the matching child node wasn't found, allocate and link a new one
            if (!found) {
                std::size_t new_node_idx = nodes.size();
                nodes.push_back(Node{topmost, null_idx, null_idx});

                if (prev_sibling_idx == null_idx) {
                    // This is the very first child of the current node
                    nodes[current_idx].first_child = new_node_idx;
                } else {
                    // Append to the end of the existing sibling linked-list
                    nodes[prev_sibling_idx].next_sibling = new_node_idx;
                }
                child_idx = new_node_idx;
            }

            // 4. Move cleanly to the next node down the branch using indices
            current_idx = child_idx;
        }
    }

    // This function is non-recursive on purpose to avoid stack-overflows in the JVMTI agent.
    void to_json(jvmtiEnv *_jvmti, boost::iostreams::filtering_ostream& out) const {
        if (nodes.empty()) return;

        struct StackFrame {
            std::size_t node_idx;
            std::size_t current_child_idx;
            bool initial_visit;
        };

        std::vector<StackFrame> stack;
        // Start with the root node at index 0
        stack.push_back(StackFrame{0, nodes[0].first_child, true});

        while (!stack.empty()) {
            auto& frame = stack.back();

            if (frame.initial_visit) {
                out << "{"sv;
                frame.initial_visit = false;
            }

            if (frame.current_child_idx != null_idx) {
                // Check if this child is the first child of the parent to handle commas correctly
                if (frame.current_child_idx != nodes[frame.node_idx].first_child) {
                    out << ","sv;
                }

                std::size_t child_idx = frame.current_child_idx;
                const auto& child_node = nodes[child_idx];

                out << "\""sv << child_node.call_site << "\": "sv;

                // Advance the child index for the current frame before descending
                frame.current_child_idx = child_node.next_sibling;

                // Push child node onto the stack to simulate recursive call
                stack.push_back(StackFrame{child_idx, child_node.first_child, true});
            } else {
                // All children processed, close the object and pop the frame
                out << "}"sv;
                stack.pop_back();
            }
        }
    }

    unsigned int size() const {
        return nodes.size();
    }

    unsigned int depth() const {
        if (nodes.empty()) {
            return 0;
        }

        unsigned int max_depth = 0;

        // Stack pairs: [Node Index, Current Depth]
        std::vector<std::pair<std::size_t, unsigned int>> stack;
        stack.reserve(64); // Safe stack budget for typical stack depths

        // Start traversing from the root node (index 0) at depth 1
        stack.push_back({0, 1});

        while (!stack.empty()) {
            auto [current_idx, current_depth] = stack.back();
            stack.pop_back();

            max_depth = std::max(max_depth, current_depth);

            // Push all direct children of the current node onto the stack
            std::size_t child_idx = nodes[current_idx].first_child;
            while (child_idx != null_idx) {
                stack.push_back({child_idx, current_depth + 1});
                child_idx = nodes[child_idx].next_sibling;
            }
        }

        return max_depth;
    }
};

static Call_Tree call_tree;

static std::mutex method_entry_mutex;
static unsigned long long method_calls = 0;
static const jint max_stack_depth = 1000;
static jvmtiFrameInfo stack_trace[max_stack_depth];
static jint stack_size;

void write_cg_to_file(jvmtiEnv *jvmti) {
    // Create an ordinary output file stream in binary mode
    std::ofstream call_graph_file(call_graph_file_name, std::ios::binary);

    // Create a filtering stream and push the Gzip compressor
    boost::iostreams::filtering_ostream out;

    std::streamsize buffer_size = 64 * 1024;
    boost::iostreams::gzip_params params;
    params.level = boost::iostreams::gzip::default_compression;
    out.push(boost::iostreams::gzip_compressor(params, buffer_size));
    out.push(call_graph_file); // Pipe the compressed data directly to your file

    out << "{"sv;

    {
        // std::cout << "Write call tree ...\n" << std::flush;

        out << "\"callTree\": "sv;
        call_tree.to_json(jvmti, out);

        boost::iostreams::flush(out);

        // std::cout << "Write call-sites ...\n" << std::flush;

        out << ", \"callSites\": {"sv;
        bool first = true;
        for (const auto& callSite : call_site_pool) {
            if (!first) out << ",\n"sv;

            out << "\""sv << std::addressof(callSite) << "\": "sv;
            callSite.to_json(jvmti, out);

            first = false;
        }
        out << "}"sv;

        boost::iostreams::flush(out);

        out << ", \"methods\": {"sv;
        first = true;
        for (const auto& method : method_pool) {
            if (!first) out << ",\n"sv;

            out << "\""sv << std::addressof(method) << "\": "sv;
            method.to_json(jvmti, out);

            first = false;
        }
        out << "}"sv;

        boost::iostreams::flush(out);
    }

    out << "}"sv;

    boost::iostreams::close(out);

    // std::cout << call_graph_file_name << " size: " << std::filesystem::file_size(call_graph_file_name) << "\n" << std::flush;
}

// Helper function to convert a raw frame to a readable method name
void print_method_info(jvmtiEnv *jvmti, jmethodID method, jlocation location) {
    char *method_name = nullptr;
    char *signature = nullptr;
    jclass declaring_class;
    char *class_signature = nullptr;

    // Get method details
    if (jvmti->GetMethodName(method, &method_name, &signature, nullptr) == JVMTI_ERROR_NONE) {
        // Get class details
        if (jvmti->GetMethodDeclaringClass(method, &declaring_class) == JVMTI_ERROR_NONE) {
            if (jvmti->GetClassSignature(declaring_class, &class_signature, nullptr) == JVMTI_ERROR_NONE) {
                std::cout <<class_signature << ": " << method_name << signature << " at " << location << std::endl;
                jvmti->Deallocate((unsigned char*)class_signature);
            }
        }
        jvmti->Deallocate((unsigned char*)method_name);
        jvmti->Deallocate((unsigned char*)signature);
    }
}

jvmtiFrameInfo find_closures_invoke_dynamic(jvmtiEnv *jvmti, JNIEnv* jni, jthread thread) {
    if (jvmti->GetStackTrace(thread, 0, max_stack_depth, stack_trace, &stack_size) != JVMTI_ERROR_NONE) {
        throw std::runtime_error("cannot get stacktrace.");
    }

    for (int i = 0; i < stack_size; ++i) {
        if (stack_trace[i].method == methodHandleNativesLinkCallSite && i+1 < stack_size) {
            return stack_trace[i+1];
        }
    }

    throw std::runtime_error("Could not find closures invoke dynamic");
}

namespace std {
    void replace_all(std::string& str, const std::string& from, const std::string& to) {
        if (from.empty()) return; // Prevent infinite loops

        size_t start_pos = 0;
        // Loop as long as the substring is found
        while ((start_pos = str.find(from, start_pos)) != std::string::npos) {
            str.replace(start_pos, from.length(), to);
            // Advance position past the replacement to handle overlapping patterns
            start_pos += to.length();
        }
    }
}


std::string jvm_type_to_closure_name(std::string jvm_type, std::string prepend_to_first = "", std::string append_to_first = "") {
    if (jvm_type.empty()) {
        return "";
    } else if (jvm_type.starts_with("L")) {
        size_t object_end = jvm_type.find(";");
        std::string object_type = jvm_type.substr(1, object_end - 1);
        std::replace(object_type.begin(), object_type.end(), '/', '_');
        std::replace_all(object_type, "$", "__");
        std::string rest = jvm_type.substr(object_end + 1);
        return prepend_to_first + object_type + append_to_first + jvm_type_to_closure_name(rest, "_");
    } else if (jvm_type.starts_with("[")) {
        jvm_type = jvm_type.substr(1, jvm_type.length() - 1);
        return jvm_type_to_closure_name(jvm_type, prepend_to_first, "_array");
    } else {
        std::string result;
        switch (jvm_type.front()) {
            case 'B': result = "byte"; break;
            case 'C': result = "char"; break;
            case 'D': result = "double"; break;
            case 'F': result = "float"; break;
            case 'I': result = "int"; break;
            case 'J': result = "long"; break;
            case 'S': result = "short"; break;
            case 'V': result = "void"; break;
            case 'Z': result = "boolean"; break;
            default: throw std::runtime_error("Do not recognize JVM type: " + jvm_type);
        }

        std::string rest = jvm_type.substr(1);

        return prepend_to_first + result + append_to_first + jvm_type_to_closure_name(rest, "_");
    }
}

std::string jvm_method_signature_to_closure_name(std::string method_signature) {
    size_t parameter_end = method_signature.find(")");
    std::string parameters = method_signature.substr(1, parameter_end - 1);
    std::string return_type = method_signature.substr(parameter_end + 1);
    return jvm_type_to_closure_name(return_type) + jvm_type_to_closure_name(parameters, "_");
}

void add_closure_renaming(std::string jvm_internal_closure_name, jvmtiFrameInfo invoke_dynamic) {
    jclass declaring_class;
    char *jvm_class_signature = nullptr;
    char *jvm_method_name = nullptr;
    char *jvm_method_signature = nullptr;

    if (jvmti->GetMethodDeclaringClass(invoke_dynamic.method, &declaring_class) == JVMTI_ERROR_NONE) {
        if (jvmti->GetClassSignature(declaring_class, &jvm_class_signature, nullptr) == JVMTI_ERROR_NONE) {
            if (jvmti->GetMethodName(invoke_dynamic.method, &jvm_method_name, &jvm_method_signature, nullptr) == JVMTI_ERROR_NONE) {

                // Prepare class name
                std::string class_name = std::string(jvm_class_signature);
                class_name = class_name.substr(1, class_name.length() - 2);

                std::string method_name = std::string(jvm_method_name);
                std::replace(method_name.begin(), method_name.end(), '<', '_');
                std::replace(method_name.begin(), method_name.end(), '>', '_');

                std::string method_signature = jvm_method_signature_to_closure_name(jvm_method_signature);

                std::string closure_name = class_name + "_" + method_name + "_" + method_signature + "_" + std::to_string(invoke_dynamic.location) + "$$Lambda";

                if (!edges_mode) std::cout << "Rename " << jvm_internal_closure_name << " to " << closure_name << std::endl;

                closure_renaming[jvm_internal_closure_name] = closure_name;

                jvmti->Deallocate((unsigned char*)jvm_method_name);
                jvmti->Deallocate((unsigned char*)jvm_method_signature);
            }
            jvmti->Deallocate((unsigned char*)jvm_class_signature);
        }
    }

}

void JNICALL ClassPrepare(jvmtiEnv *jvmti,
            JNIEnv* jni,
            jthread thread,
            jclass klass) {
    std::lock_guard<std::mutex> lock(method_entry_mutex);

    char* signature = nullptr;
    char* generic = nullptr;

    jvmtiError error = jvmti->GetClassSignature(klass, &signature, &generic);

    try {
        if (error == JVMTI_ERROR_NONE) {
            if (signature != nullptr) {
                std::string closure_name(signature);
                if (closure_name.contains("$$Lambda")) {
                    jvmtiFrameInfo invoke_dynamic = find_closures_invoke_dynamic(jvmti, jni, thread);

                    add_closure_renaming(closure_name, invoke_dynamic);
                }
            }
        }
    } catch (const std::runtime_error& e) {
        std::cerr << "JVMTI Agent - ClassPrepare: Caught runtime error: "sv << e.what() << std::endl;
    } catch (...) {
        std::cerr << "JVMTI Agent - ClassPrepare: unknown exception\n"sv;
    }


    if (signature != nullptr) jvmti->Deallocate((unsigned char*)signature);
    if (generic != nullptr) jvmti->Deallocate((unsigned char*)generic);
}


void JNICALL MethodEntry(jvmtiEnv *jvmti, JNIEnv* jni, jthread thread, jmethodID method) {
    std::lock_guard<std::mutex> lock(method_entry_mutex);

    try {
        static const jint start_depth = 0;

        jvmtiError err;
        if ((err = jvmti->GetStackTrace(thread, start_depth, max_stack_depth, stack_trace, &stack_size)) != JVMTI_ERROR_NONE) {
            throw std::runtime_error("cannot get stacktrace.");
        }

        if (stack_size >= max_stack_depth) {
            std::cerr << "JVMTI Agent - Maximum stack depth of " << max_stack_depth << " frames reached.\n"sv;
            jni->Throw(stack_overflow_throwable);
        } else {
            call_tree.add_stack_trace(jvmti, stack_trace, stack_size);

            if (method_calls % 1000000 == 0) {
                std::cout << "method calls = "sv << method_calls << ", "sv
                        << "callTree.size = "sv << call_tree.size() << ", callTree.depth = " << call_tree.depth() << ", "sv
                        << "callSitePool.size = "sv << call_site_pool.size() << ", "sv
                        << "methodPool.size = "sv << method_pool.size();
                if (method_calls % 10000000 == 0) {
                    std::cout << ", serialize callgraph\n"sv;
                    write_cg_to_file(jvmti);
                } else {
                    std::cout << "\n"sv;
                }
                std::cout.flush();
            }
            method_calls += 1;
        }
    } catch (const std::runtime_error& e) {
        std::cerr << "JVMTI Agent - MethodEntry: Caught runtime error: "sv << e.what() << std::endl;
    } catch (...) {
        std::cerr << "JVMTI Agent - MethodEntry: unknown exception\n"sv;
    }
}

// ---------------------------------------------------------------------------------------------------------------------
// Edges mode (agent option "edges=<file>.csv.gz").
//
// The call tree of the default mode stores the stack trace of every method call. That is too expensive for programs that
// make billions of calls, e.g., the DaCapo benchmarks. The edges mode only records the set of edges
// (caller, pc of the call site, callee) and writes it in the CSV format of JCG (see ReachableMethods.writeCsv).
// The call type and the declared target of a call site are read from the bytecode of the loaded caller. They are empty
// if the instruction at the pc is not an invoke instruction (e.g., an edge to a static initializer or to a class loader)
// and the declared target of an invokedynamic instruction is empty, too.
// The line of a call site is always pc + 1 (-1 in native methods), such that the class files of the program and the JDK
// do not need to be preprocessed.

struct Edge {
    jmethodID caller;
    jlocation pc;
    jmethodID callee;

    bool operator==(const Edge& other) const = default;
};

struct Edge_Hash {
    size_t operator()(const Edge& e) const noexcept {
        size_t h = reinterpret_cast<size_t>(e.caller) * 0x9e3779b97f4a7c15ull;
        h = (h ^ (h >> 32) ^ static_cast<size_t>(e.pc)) * 0xbf58476d1ce4e5b9ull;
        h = (h ^ (h >> 32) ^ reinterpret_cast<size_t>(e.callee)) * 0x94d049bb133111ebull;
        return h ^ (h >> 31);
    }
};

static bool edges_written = false;
static std::unordered_set<Edge, Edge_Hash> edge_pool;

// The edges that this thread recorded recently, such that most calls neither lock nor access the shared set.
static constexpr size_t edge_cache_size = 4096;
static thread_local std::vector<Edge> edge_cache;

void JNICALL MethodEntryEdges(jvmtiEnv *jvmti, JNIEnv* jni, jthread thread, jmethodID method) {
    Edge edge{nullptr, -1, method};
    jvmtiError err = jvmti->GetFrameLocation(nullptr, 1, &edge.caller, &edge.pc);
    if (err == JVMTI_ERROR_NO_MORE_FRAMES)
        return; // called by the JVM or by native code without a Java caller
    if (err == JVMTI_ERROR_WRONG_PHASE)
        return; // the JVM is starting or has ended
    if (err != JVMTI_ERROR_NONE) {
        std::cerr << "JVMTI Agent - MethodEntry: cannot get the caller: error " << err << std::endl;
        return;
    }

    if (edge_cache.empty())
        edge_cache.resize(edge_cache_size, Edge{nullptr, -1, nullptr});
    Edge& cached = edge_cache[Edge_Hash()(edge) % edge_cache_size];
    if (cached == edge)
        return;
    cached = edge;

    std::lock_guard<std::mutex> lock(method_entry_mutex);
    if (!edges_written)
        edge_pool.insert(edge);
}

// Converts the type descriptor at the position pos to Java notation and advances pos.
static std::string to_java_type(const std::string& descriptor, size_t& pos) {
    std::string dimensions;
    while (descriptor.at(pos) == '[') {
        dimensions += "[]";
        pos++;
    }
    std::string type;
    char kind = descriptor[pos++];
    switch (kind) {
        case 'B': type = "byte"; break;
        case 'C': type = "char"; break;
        case 'D': type = "double"; break;
        case 'F': type = "float"; break;
        case 'I': type = "int"; break;
        case 'J': type = "long"; break;
        case 'S': type = "short"; break;
        case 'V': type = "void"; break;
        case 'Z': type = "boolean"; break;
        case 'L': {
            size_t end = descriptor.find(';', pos);
            type = descriptor.substr(pos, end - pos);
            std::replace(type.begin(), type.end(), '/', '.');
            pos = end + 1;
            break;
        }
        default: throw std::runtime_error("Do not recognize JVM type: " + descriptor);
    }
    return type + dimensions;
}

// "pkg.Class: ret name(param,...)"
static std::string to_java_method(const std::string& class_descriptor, const std::string& name, const std::string& signature) {
    size_t pos = 0;
    std::string result = to_java_type(class_descriptor, pos);
    pos = signature.find(')') + 1;
    result += ": " + to_java_type(signature, pos) + " " + name + "(";
    pos = 1;
    while (signature.at(pos) != ')') {
        if (pos > 1) result += ",";
        result += to_java_type(signature, pos);
    }
    return result + ")";
}

struct Constant_Pool {
    std::vector<unsigned char> bytes;
    std::vector<size_t> offsets; // of the tags of the entries

    unsigned int u1(size_t offset) const { return bytes.at(offset); }
    unsigned int u2(size_t offset) const { return u1(offset) << 8 | u1(offset + 1); }

    Constant_Pool() = default;

    Constant_Pool(const unsigned char* data, jint length, jint count): bytes(data, data + length), offsets(count, 0) {
        size_t offset = 0;
        for (jint i = 1; i < count; i++) {
            offsets[i] = offset;
            switch (u1(offset)) {
                case 1: offset += 3 + u2(offset + 1); break;            // Utf8
                case 5: case 6: offset += 9; i++; break;                // Long, Double
                case 7: case 8: case 16: case 19: case 20: offset += 3; break;
                case 15: offset += 4; break;                            // MethodHandle
                default: offset += 5; break;
            }
        }
    }

    std::string utf8(unsigned int index) const {
        size_t offset = offsets.at(index);
        size_t length = u2(offset + 1);
        return std::string(reinterpret_cast<const char*>(bytes.data()) + offset + 3, length);
    }

    // The method that a Methodref or InterfaceMethodref refers to.
    std::string method_ref(unsigned int index) const {
        size_t ref = offsets.at(index);
        size_t name_and_type = offsets.at(u2(ref + 3));
        std::string class_name = utf8(u2(offsets.at(u2(ref + 1)) + 1));
        std::string descriptor = class_name.starts_with("[") ? class_name : "L" + class_name + ";";
        return to_java_method(descriptor, utf8(u2(name_and_type + 1)), utf8(u2(name_and_type + 3)));
    }
};

struct Edges_Writer {
    jvmtiEnv *jvmti;
    JNIEnv *jni;
    std::unordered_map<jmethodID, std::string> method_names;
    std::unordered_map<std::string, Constant_Pool> constant_pools;

    const std::string& method_name(jmethodID method) {
        auto [it, inserted] = method_names.try_emplace(method);
        if (inserted) {
            jclass cls;
            char *class_signature, *name, *signature;
            if (jvmti->GetMethodDeclaringClass(method, &cls) != JVMTI_ERROR_NONE) return it->second;
            if (jvmti->GetClassSignature(cls, &class_signature, nullptr) == JVMTI_ERROR_NONE) {
                std::string descriptor(class_signature);
                jvmti->Deallocate((unsigned char*) class_signature);
                if (closure_renaming.contains(descriptor))
                    descriptor = "L" + closure_renaming[descriptor] + ";";
                else if (size_t suffix = descriptor.find('.'); suffix != std::string::npos)
                    descriptor[suffix] = '/'; // the suffix of hidden classes
                if (jvmti->GetMethodName(method, &name, &signature, nullptr) == JVMTI_ERROR_NONE) {
                    it->second = to_java_method(descriptor, name, signature);
                    jvmti->Deallocate((unsigned char*) name);
                    jvmti->Deallocate((unsigned char*) signature);
                }
            }
            jni->DeleteLocalRef(cls);
        }
        return it->second;
    }

    const Constant_Pool& constant_pool(jclass cls) {
        // classes of different class loaders can have the same name
        char* signature = nullptr;
        jint hash = 0;
        jvmti->GetClassSignature(cls, &signature, nullptr);
        jvmti->GetObjectHashCode(cls, &hash);
        std::string key = std::string(signature == nullptr ? "" : signature) + "@" + std::to_string(hash);
        jvmti->Deallocate((unsigned char*) signature);
        auto [it, inserted] = constant_pools.try_emplace(key);
        if (inserted) {
            jint count, length;
            unsigned char* bytes;
            if (jvmti->GetConstantPool(cls, &count, &length, &bytes) == JVMTI_ERROR_NONE) {
                it->second = Constant_Pool(bytes, length, count);
                jvmti->Deallocate(bytes);
            }
        }
        return it->second;
    }

    // The call type and the declared target of a call site.
    std::pair<std::string, std::string> call_site(jmethodID method, jlocation pc) {
        std::pair<std::string, std::string> result;
        jint length;
        unsigned char* code;
        if (pc < 0 || jvmti->GetBytecodes(method, &length, &code) != JVMTI_ERROR_NONE) return result;
        if (pc + 2 < length) {
            static const char* const call_types[] =
                {"invokevirtual", "invokespecial", "invokestatic", "invokeinterface", "invokedynamic"};
            int opcode = code[pc];
            if (opcode >= 0xb6 && opcode <= 0xba) {
                result.first = call_types[opcode - 0xb6];
                jclass cls;
                if (opcode != 0xba && jvmti->GetMethodDeclaringClass(method, &cls) == JVMTI_ERROR_NONE) {
                    try {
                        result.second = constant_pool(cls).method_ref(code[pc + 1] << 8 | code[pc + 2]);
                    } catch (const std::exception& e) {
                        // hidden classes of the JVM can have patched constant pools
                        result.second = "";
                    }
                    jni->DeleteLocalRef(cls);
                }
            }
        }
        jvmti->Deallocate(code);
        return result;
    }

    void write() {
        std::ofstream file(call_graph_file_name, std::ios::binary);
        boost::iostreams::filtering_ostream out;
        out.push(boost::iostreams::gzip_compressor());
        out.push(file);
        std::unordered_set<std::string> lines; // different methods can have the same name (class loaders, closures)
        for (const Edge& edge : edge_pool) {
            const std::string caller = method_name(edge.caller);
            const std::string callee = method_name(edge.callee);
            if (caller.empty() || callee.empty()) continue;
            auto [call_type, declared_target] = call_site(edge.caller, edge.pc);
            lines.insert(caller + "|" + std::to_string(edge.pc < 0 ? -1 : edge.pc + 1) + "|" + std::to_string(edge.pc)
                + "|" + call_type + "|" + declared_target + "|" + callee + "|");
        }
        std::vector<std::string_view> sorted(lines.begin(), lines.end());
        std::sort(sorted.begin(), sorted.end());
        out << "caller|line|pc|call-type|declared-target|target|info\n"sv;
        for (const auto& line : sorted) out << line << "\n"sv;
        boost::iostreams::close(out);
        std::cerr << "JVMTI Agent - " << sorted.size() << " edges written to " << call_graph_file_name << std::endl;
    }
};

void JNICALL VMInit(jvmtiEnv *jvmti, JNIEnv* jni, jthread thread) {
    if (!edges_mode) std::cout << "JVMTI Agent - VMInit\n"sv;

    jclass stackOverflowClass = jni->FindClass("java/lang/StackOverflowError");
    jmethodID stackOverflowCtor = jni->GetMethodID(stackOverflowClass, "<init>", "()V");
    jobject stackOverflowLocalRef = jni->NewObject(stackOverflowClass, stackOverflowCtor);
    stack_overflow_throwable = (jthrowable) jni->NewGlobalRef(stackOverflowLocalRef);

    if (stack_overflow_throwable == NULL)
        std::cerr << "JVMTI Agent - Could create stackoverflow object\n"sv;

    jclass methodHandleNatives = jni->FindClass("java/lang/invoke/MethodHandleNatives");
    methodHandleNativesLinkCallSite = jni->GetStaticMethodID(
        methodHandleNatives,
        "linkCallSite",
        "(Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;[Ljava/lang/Object;)Ljava/lang/invoke/MemberName;"
    );

    if (methodHandleNativesLinkCallSite == NULL)
        std::cerr << "JVMTI Agent - Could not find MethodHandleNatives.linkCallSite\n"sv;
}

JNIEXPORT void JNICALL VMDeath(jvmtiEnv *jvmti, JNIEnv* jni) {
    std::lock_guard<std::mutex> lock(method_entry_mutex);
    if (edges_mode) {
        edges_written = true;
        Edges_Writer{jvmti, jni}.write();
        return;
    }
    std::cout << "JVMTI Agent - VMDeath: Start final serialization.\n"sv;
    write_cg_to_file(jvmti);
    std::cout << "JVMTI Agent - VMDeath: Final serialization finished.\n"sv;
}

JNIEXPORT jint JNICALL Agent_OnLoad(JavaVM *vm, char *options, void *reserved) {
    call_graph_file_name = options;
    if (options != nullptr && std::string_view(options).starts_with("edges=")) {
        edges_mode = true;
        call_graph_file_name = options + strlen("edges=");
    }

    vm->GetEnv((void**)&jvmti, JVMTI_VERSION_1_1);

    jvmtiCapabilities capabilities = {0};
    if (edges_mode) {
        capabilities.can_get_bytecodes = 1;
        capabilities.can_get_constant_pool = 1;
#ifdef JVMTI_VERSION_21
        // otherwise there are no events in virtual threads (the bit is never set in older JVMs)
        jvmtiCapabilities potential = {0};
        jvmti->GetPotentialCapabilities(&potential);
        capabilities.can_support_virtual_threads = potential.can_support_virtual_threads;
#endif
    }
    capabilities.can_generate_method_entry_events = 1;
    capabilities.can_get_line_numbers = 1;
    jvmti->AddCapabilities(&capabilities);

    jvmtiEventCallbacks callbacks = {0};
    callbacks.VMInit = VMInit;
    callbacks.MethodEntry = edges_mode ? MethodEntryEdges : MethodEntry;
    callbacks.ClassPrepare = ClassPrepare;
    callbacks.VMDeath = VMDeath;
    jvmti->SetEventCallbacks(&callbacks, sizeof(callbacks));

    jvmti->SetEventNotificationMode(JVMTI_ENABLE, JVMTI_EVENT_VM_INIT, NULL);
    jvmti->SetEventNotificationMode(JVMTI_ENABLE, JVMTI_EVENT_CLASS_PREPARE, NULL);
    jvmti->SetEventNotificationMode(JVMTI_ENABLE, JVMTI_EVENT_METHOD_ENTRY, NULL);
    jvmti->SetEventNotificationMode(JVMTI_ENABLE, JVMTI_EVENT_VM_DEATH, NULL);

    return 0;
}
