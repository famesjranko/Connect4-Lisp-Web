export type Player = "x" | "o";
export interface SearchResult {
    column: number | null;
    score: number;
    evaluations: number;
}
export declare function evaluate(moves: number[], player: Player): number;
export declare function search(moves: number[], depth: number): SearchResult;
