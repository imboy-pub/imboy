-- 迁移 00000296: adm_user.nickname 双重编码乱码修复（ADM-NICKNAME-MOJIBAKE-001）
-- 00000296_adm_user_nickname_double_encoding_repair.up.sql
--
-- 背景：
--   后台「新增管理员」接口 adm_admin_handler:create_action/3 旧实现按
--     unicode:characters_to_binary(string:trim(ec_cnv:to_list(Binary)))
--   规范化昵称。ec_cnv:to_list/1 对 binary 等价 binary_to_list/1（逐字节 0..255），
--   characters_to_binary/1 再把每个字节当码点编码一次，于是 UTF-8 中文
--   「系统管理员1」入库成「ç³»ç»Ÿç®¡ç†å‘˜1」。代码侧已改为按 UTF-8 解释
--   （elib_str:normalize_binary/1）；本迁移清洗已落库的历史脏值。
--
-- 判据（只命中双重编码，不误伤正常数据）：
--   双重编码后每个原始字节变成一个 U+0080..U+00FF 字符，因此必然出现
--   「UTF-8 前导字节字符 [U+00C2..U+00F4] + 续字节字符 [U+0080..U+00BF]」相邻对。
--   正常中文（U+4E00 起）不含 U+0080..U+00FF；正常 Latin-1 名字（如 Müller）
--   也不构成该相邻对，不会被命中。
--
-- 还原：convert_from(convert_to(nickname,'LATIN1'),'UTF8')
--   把每个码点按字节取回，再按 UTF-8 解码；真实 Latin-1 文本（如单字节 é）
--   会抛 22021 invalid byte sequence，由 EXCEPTION 捕获后跳过、保持原值。
--
-- 幂等：还原后的文本不再匹配判据，重复执行是空操作。
-- 多层编码：如果同一条记录被旧实现反复保存过（每次编辑叠加一层），本迁移
--   会在单行内逐层剥离（最多 5 层），直到不可逆或不再变化，避免「修一层、
--   下一次编辑又变乱码」的残留。
-- 范围：只改 nickname；email/mobile 正常为 ASCII，不在本次清洗范围。
-- 回滚：见 00000296_adm_user_nickname_double_encoding_repair.down.sql。

DO $$
DECLARE
    rec record;
    candidate text;
    fixed text;
    layer integer;
    changed integer := 0;
BEGIN
    FOR rec IN
        SELECT id, nickname
          FROM public.adm_user
         WHERE nickname ~ (
                   '[' || chr(194) || '-' || chr(244) || ']'
                       || '[' || chr(128) || '-' || chr(191) || ']'
               )
    LOOP
        fixed := rec.nickname;
        FOR layer IN 1..5 LOOP
            BEGIN
                candidate := convert_from(convert_to(fixed, 'LATIN1'), 'UTF8');
            EXCEPTION WHEN others THEN
                -- 不是可逆的双重编码（真实 Latin-1 文本等）：保留上一层结果
                EXIT;
            END;
            EXIT WHEN candidate = fixed;
            fixed := candidate;
        END LOOP;

        IF fixed IS DISTINCT FROM rec.nickname THEN
            UPDATE public.adm_user
               SET nickname = fixed,
                   updated_at = clock_timestamp()
             WHERE id = rec.id;
            changed := changed + 1;
        END IF;
    END LOOP;

    RAISE NOTICE 'adm_user.nickname mojibake repair: % row(s) fixed', changed;
END $$;
