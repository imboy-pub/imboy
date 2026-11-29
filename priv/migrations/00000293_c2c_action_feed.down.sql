DROP TRIGGER c2c_action_feed_publish ON public.c2c_action_receipt;
--;
DROP FUNCTION public.publish_c2c_action_feed();
--;
-- Preserve the reserved c2ca: account counters as cursor floors. Reapplying
-- the migration replays retained source facts above any saved client cursor.
DROP TABLE public.c2c_action_feed;
